package io.github.kijuky.jade.load

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.zio.AgentContext
import io.github.kijuky.jade.zio.Behaviour
import io.github.kijuky.jade.zio.ZioAgent
import io.github.kijuky.jade.zio.ZioPlatform
import zio.Duration
import zio.Exit
import zio.Fiber
import zio.Runtime
import zio.Scope
import zio.Task
import zio.UIO
import zio.Unsafe
import zio.ZEnvironment
import zio.ZIO

/** `jade-on-zio` のコンテナーです。 */
private[load] final class ZioLoad private (
    platform: ZioPlatform,
    scope: Scope.Closeable
) extends LoadPlatform {

  def id(localName: String): AgentId =
    platform.agentId(LocalName(localName))

  def spawn(localName: String, agent: LoadAgent): Unit = {
    ZioLoad.now(platform.spawn(LocalName(localName), ZioLoad.adapt(agent)))
    ()
  }

  def kill(localName: String): Unit = {
    ZioLoad.now(platform.kill(LocalName(localName)))
    ()
  }

  def agents: Int =
    ZioLoad.now(platform.agentNames).size

  def fibers: Int =
    ZioLoad.now(Fiber.roots).size

  def close(): Unit =
    ZioLoad.now(scope.close(Exit.unit))
}

private[load] object ZioLoad {

  def apply(role: LoadPlatform.Role, ports: LoadPlatform.Ports): ZioLoad = {
    val containers = Endpoint.loopback(ports.containers)
    val http = Endpoint.loopback(ports.http)
    val name = PlatformName(role.platformName)
    val starting =
      role match {
        case LoadPlatform.Role.Main =>
          ZioPlatform.main(name, containers, http)
        case LoadPlatform.Role.Far    => ZioPlatform.start(name, http)
        case LoadPlatform.Role.Member =>
          ZioPlatform.join(containers, Endpoint.loopback(Port.Any), http)
      }
    now(Scope.make.flatMap(scope => {
      starting
        .provideEnvironment(ZEnvironment(scope))
        .map(platform => new ZioLoad(platform, scope))
    }))
  }

  private def now[A](effect: Task[A]): A =
    Unsafe.unsafely(
      Runtime.default.unsafe.run(effect).getOrThrowFiberFailure()
    )

  private def adapt(agent: LoadAgent): ZioAgent =
    ZioAgent(context => {
      val pause = Duration.fromScala(agent.pause)
      def answer(message: AclMessage): UIO[Unit] =
        ZIO.sleep(pause).unless(pause.isZero) *>
          send(context, agent.receive(incoming(message)))
      send(context, agent.start()) *>
        Behaviour.cyclic(context.receive.flatMap(answer))
    })

  private def send(
      context: AgentContext,
      messages: Seq[LoadAgent.Outgoing]
  ): UIO[Unit] =
    ZIO.foreachDiscard(messages)(message => context.send(outgoing(message)))

  /** 受け取ったメッセージを、プラットフォームによらない形にします。 */
  def incoming(message: AclMessage): LoadAgent.Incoming =
    LoadAgent.Incoming(
      message.sender.getOrElse(AgentId("unknown")),
      message.performative == Performative.Failure,
      message.content
    )

  def outgoing(message: LoadAgent.Outgoing): AclMessage =
    AclMessage(Performative.Inform, Seq(message.to), message.content)
}
