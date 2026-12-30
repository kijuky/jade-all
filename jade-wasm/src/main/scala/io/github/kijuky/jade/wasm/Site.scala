package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.wasm.common.WasmHost
import io.github.kijuky.jade.wasm.common.mobility.Landing
import jade.core.AID
import jade.core.behaviours.TickerBehaviour
import scodec.bits.ByteVector

import java.time.Instant
import scala.collection.concurrent.TrieMap
import scala.util.Try

/** 受け入れエージェントの居る、この JVM のコンテナーです。同じプラットフォームのほかのコンテナーから、エージェントを受け入れます。 */
private final class Site(host: WasmHost, dock: WasmDock) {
  private val arriving = TrieMap.empty[LandedAgent, Site.Pending]
  private val leaving = TrieMap.empty[Moving, Instant]

  /** 運ばれてきたエージェントを、起動せずに作ります。 */
  def receive(
      name: LocalName,
      copy: Boolean,
      luggage: ByteVector
  ): Either[String, LandedAgent] =
    Landing
      .prepare(host, dock.idOf(name), luggage, copy)
      .map(landing => {
        val agent = LandedAgent(landing)
        arriving.put(agent, Site.Pending(name, landing, host.deadline, false))
        agent
      })

  /** `agent` を、ほかのコンテナーに運び始めました。 */
  def seeOff(agent: Moving): Unit = {
    leaving.put(agent, host.deadline)
  }

  /** 結果が分からないまま時間の過ぎた移動を、ロケーションから決めます。
    *
    * JADE は、移動の途中で相手のコンテナーが落ちると、残った側を止めたままにします。
    */
  def watch(): Unit = {
    dock.addBehaviour(
      new TickerBehaviour(dock, Site.Glance) {
        override protected def onTick(): Unit = {
          val now = host.clock.instant
          arriving.foreach((agent, pending) => {
            if (agent.hasBegun) arriving.remove(agent)
            else if (pending.until.isBefore(now)) decide(agent, pending)
          })
          leaving.foreach((agent, until) => {
            if (!agent.isLeaving) leaving.remove(agent)
            else if (until.isBefore(now)) decide(agent)
          })
        }
      }
    )
  }

  private def decide(agent: LandedAgent, pending: Site.Pending): Unit = {
    val waiting = pending.copy(until = host.deadline)
    arriving.replace(agent, waiting)
    whereIs(pending.name)({
      case place: Whereabouts.At if dock.isHere(place) && !pending.retried =>
        arriving.replace(agent, waiting.copy(retried = true))
        Try(dock.getContainerController.getAgent(pending.name).start())
      case Whereabouts.Unknown => ()
      case _                   =>
        arriving.remove(agent)
        pending.landing.discard()
    })
  }

  private def decide(agent: Moving): Unit = {
    leaving.replace(agent, host.deadline)
    whereIs(LocalName(agent.getLocalName))({
      case place: Whereabouts.At if dock.isHere(place) => ()
      case Whereabouts.Unknown                         => ()
      case _                                           => agent.retire()
    })
  }

  private def whereIs(name: LocalName)(answer: Whereabouts => Unit): Unit = {
    Whereabouts
      .ask(dock, AID(name, AID.ISLOCALNAME), host.deadline)(answer)
  }
}

private object Site {

  /** 時間の過ぎた移動が無いかを確かめる間隔です。ミリ秒です。 */
  private val Glance = 1000L

  private val all = TrieMap.empty[String, Site]

  /** 動き始めるのを待っているエージェントです。
    *
    * @param retried 結果が届かなかったので、こちらから動かし始めたかどうかです
    */
  private final case class Pending(
      name: LocalName,
      landing: Landing,
      until: Instant,
      retried: Boolean
  )

  def open(host: WasmHost, dock: WasmDock): Unit = {
    val site = Site(host, dock)
    all.put(key(dock.here.getName, dock.getHap), site)
    site.watch()
  }

  def close(dock: WasmDock): Unit = {
    all.remove(key(dock.here.getName, dock.getHap))
  }

  def find(container: String, platform: String): Option[Site] =
    all.get(key(container, platform))

  // JADE は 1 つの JVM でいくつものコンテナーを動かせるので、名前で見分けます
  private def key(container: String, platform: String): String =
    AgentName.key(s"$container@$platform")
}
