package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.wasm.common.mobility.Automaton
import io.github.kijuky.jade.wasm.common.mobility.Reason
import jade.core.AID
import jade.core.Agent
import jade.core.LifeCycle
import jade.core.Location
import jade.core.behaviours.OneShotBehaviour
import jade.core.mobility.AgentMobilityService

import java.io.NotSerializableException
import java.time.Instant
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicReference

/** 同じプラットフォームのほかのコンテナーに、JADE の AgentMobility サービスで移動します。
  *
  * モジュールが頼んだときも、`doMove` や AMS に頼まれたときも、同じ手順です。
  */
private trait Moving extends Agent {
  // どれもエージェントと一緒には運びません。代わりに [[Traveler]] を運びます
  private val heading = AtomicReference(Option.empty[Moving.Heading])
  private val leaving = AtomicBoolean()
  private val paused = AtomicBoolean()

  private[wasm] def automaton: Option[Automaton]

  /** 移り終えました。このエージェントは、もう動きません。 */
  private[wasm] def onDeparted(): Unit

  /** 移れなかったので、ここで続けます。 */
  private[wasm] def onStranded(reason: Reason): Unit

  private[wasm] def isLeaving: Boolean = leaving.get()

  /** 移る途中です。届いたメッセージは、JADE が移動先に運べるように、キューに残しておきます。 */
  private[wasm] def isPaused: Boolean = paused.get()

  private[wasm] def isHere(place: Whereabouts.At): Boolean =
    place.container.getName.equalsIgnoreCase(here.getName)

  /** `dock` の居るコンテナーに移ります。 */
  private[wasm] def carry(dock: AgentId, until: Instant): Unit = {
    paused.set(true)
    val name = AID(dock.name, dock.name.contains('@'))
    Whereabouts.ask(this, name, until)({
      case place: Whereabouts.At if isHere(place) =>
        strand(Reason.AlreadyPresent)
      case Whereabouts.At(container) => doMove(container)
      case _                         => strand(Reason.Unreachable)
    })
  }

  private def strand(reason: Reason): Unit = {
    paused.set(false)
    onStranded(reason)
  }

  override def doMove(destination: Location): Unit = {
    heading.set(
      Some(Moving.Heading(destination.getName, getLocalName, false))
    )
    super.doMove(destination)
  }

  override def doClone(destination: Location, newName: String): Unit = {
    heading.set(Some(Moving.Heading(destination.getName, newName, true)))
    super.doClone(destination, newName)
  }

  override protected def beforeMove(): Unit = {
    leaving.set(true)
    paused.set(true)
  }

  /** JADE は、結果を状態で伝えます。移り終えると `AP_GONE` になり、`takeDown` は呼びません。 */
  override def changeStateTo(state: LifeCycle): Unit = {
    super.changeStateTo(state)
    if (isLeaving && getState != AgentMobilityService.AP_TRANSIT) {
      leaving.set(false)
      getState match {
        case AgentMobilityService.AP_GONE => onDeparted()
        case Agent.AP_DELETED             => ()
        case _                            =>
          val isStill =
            heading.get().exists(_.container.equalsIgnoreCase(here.getName))
          // JADE は理由を伝えないので、ログで確かめます
          val reason =
            if (isStill) Reason.AlreadyPresent else Reason.Unreachable
          addBehaviour(
            new OneShotBehaviour(this) {
              override def action(): Unit = {
                strand(reason)
              }
            }
          )
      }
    }
  }

  /** 移動先が動かし始めたはずなのに、JADE が移り終えたことにしないので、終わらせます。 */
  private[wasm] def retire(): Unit = {
    changeStateTo(
      new LifeCycle(AgentMobilityService.AP_GONE) {
        override def alive(): Boolean = false
      }
    )
  }

  /** JADE がエージェントを運ぶために書くときに、代わりのものを渡します。 */
  protected def writeReplace(): Object = {
    val traveler =
      for {
        to <- heading.get().toRight("only a move or a clone can be written")
        agent <- automaton.toRight("not running")
        luggage <- agent.pack(!to.copy)
      } yield {
        if (!to.copy) Site.find(here.getName, getHap).foreach(_.seeOff(this))
        Traveler(to.container, getHap, to.name, to.copy, luggage.toArray)
      }
    traveler
      .fold(problem => throw NotSerializableException(problem), identity)
  }
}

private object Moving {

  /** 行き先です。
    *
    * @param name 移動先での名前です
    */
  private final case class Heading(
      container: String,
      name: String,
      copy: Boolean
  )
}
