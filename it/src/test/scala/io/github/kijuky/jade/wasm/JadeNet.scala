package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.cluster.JadeTools
import io.github.kijuky.jade.wasm.common.Counter
import io.github.kijuky.jade.wasm.common.WasmHost
import io.github.kijuky.jade.wasm.common.runtime.EndiveRuntime
import jade.core.AID
import jade.core.Agent
import jade.core.ContainerID
import jade.core.Profile
import jade.core.Runtime
import jade.core.behaviours.CyclicBehaviour
import jade.lang.acl.ACLMessage
import jade.wrapper.AgentContainer

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.concurrent.Promise
import scala.concurrent.duration.*
import scala.util.Try

/** メインコンテナーのほかにもコンテナーのある、`net` という名前の JADE のプラットフォームです。 */
private final class JadeNet(val port: Port) extends AutoCloseable {
  private val main: AgentContainer = {
    JadeTools.awaitClosed()
    val runtime = Runtime.instance()
    runtime.setCloseVM(false)
    runtime.createMainContainer(JadeTools.profile(true, port))
  }

  val desk: Desk = {
    val desk = Desk()
    main.acceptNewAgent("desk", desk).start()
    ContainerTools.await(desk.ready.future)
    desk
  }

  /** 受け入れエージェント `dock` の居る、新しいコンテナーです。 */
  def container(name: String, host: WasmHost): AgentContainer =
    JadeNet.join(name, port, host)

  override def close(): Unit = {
    Try(main.getPlatformController.kill())
  }
}

private object JadeNet {

  /** `port` のメインコンテナーに参加します。 */
  def join(name: String, port: Port, host: WasmHost): AgentContainer = {
    val profile = JadeTools.profile(false, port)
    profile.setParameter(Profile.CONTAINER_NAME, name)
    val made = Runtime.instance().createAgentContainer(profile)
    made.acceptNewAgent(dockOf(name), WasmDock(host)).start()
    made
  }

  def dockOf(container: String): String =
    s"dock-of-$container"

  /** `platforms` から来るカウンターを受け入れます。 */
  def host(platforms: String*): WasmHost =
    WasmHost(
      EndiveRuntime,
      WasmHosts.admitting(Counter.code, platforms*),
      CrashMain.limits
    )

  def place(container: String): ContainerID = {
    val id = ContainerID()
    id.setName(container)
    id
  }

  def go(container: String): String =
    s"go (agent-identifier :name ${dockOf(container)}@net)"
}

/** `net` の中から、エージェントに頼み、答えを確かめる相手です。 */
private final class Desk extends Agent {
  private val received = LinkedBlockingQueue[ACLMessage]()
  val ready: Promise[Unit] = Promise()

  override protected def setup(): Unit = {
    addBehaviour(
      new CyclicBehaviour(this) {
        override def action(): Unit = {
          Option(receive()).fold(block())(received.put)
        }
      }
    )
    ready.success(())
  }

  def tell(name: String, content: String): Unit = {
    val message = ACLMessage(ACLMessage.REQUEST)
    message.addReceiver(AID(name, AID.ISLOCALNAME))
    message.setContent(content)
    send(message)
  }

  def next(within: FiniteDuration): Option[String] =
    Option(received.poll(within.toMillis, TimeUnit.MILLISECONDS))
      .map(_.getContent)

  /** `duration` の間に届いた答えです。 */
  def during(duration: FiniteDuration): Seq[String] = {
    Thread.sleep(duration.toMillis)
    Iterator
      .continually(next(Duration.Zero))
      .takeWhile(_.nonEmpty)
      .flatten
      .toSeq
  }

  def ask(name: String, content: String): String = {
    tell(name, content)
    next(20.seconds).getOrElse("no answer")
  }
}
