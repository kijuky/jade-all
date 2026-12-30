package io.github.kijuky.jade.zio.frontend

import io.github.kijuky.jade.common.jicp.frontend.SplitMember
import io.github.kijuky.jade.common.local.IntraPlatform
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.zio.AgentContext
import io.github.kijuky.jade.zio.Behaviour
import io.github.kijuky.jade.zio.ZioAgent
import io.github.kijuky.jade.zio.ZioPlatform
import io.github.kijuky.jade.zio.jicp.ZioEngine
import zio.Exit
import zio.Promise
import zio.Scope
import zio.Task
import zio.ZIO

import scala.concurrent.Future

/** FrontEnd ごとに参加した、ZIO のコンテナーです。`scope` を閉じると、メインコンテナーから外れます。 */
private[zio] final class ZioSplitMember(
    platform: ZioPlatform,
    scope: Scope.Closeable,
    engine: ZioEngine
) extends SplitMember {

  def platformName: String = platform.name

  def address: String = platform.addresses.headOption.fold("")(identity)

  // このコンテナーの中で起きた中断と再開を反映して、メインコンテナーに通知します
  def stateChanged(localName: LocalName, suspended: Boolean): Future[Unit] =
    engine.future(platform.suspend(localName, suspended).flatMap(found => {
      ZIO.when(found)(ZioSplitMember.intra(platform)(owner => {
        ZIO.fromFuture(_ => owner.stateChanged(localName, suspended))
      })).unit
    }))

  def close(): Unit = {
    engine.future(scope.close(Exit.unit))
    ()
  }

  // 止められると、ファイバーが中断されます
  def spawnProxy(
      name: LocalName,
      received: AclMessage => Unit,
      killed: () => Unit
  ): Future[SplitMember.Proxy] =
    engine.future(for {
      started <- Promise.make[Nothing, AgentContext]
      agent =
        ZioAgent(context => {
          (started.succeed(context) *>
            Behaviour.cyclic(
              context.receive.flatMap(message => ZIO.succeed(received(message)))
            )).onInterrupt(ZIO.succeed(killed()))
        })
      _ <- platform.spawn(name, agent)
      context <- started.await
    } yield ZioSplitMember.Proxy(platform, context, engine))
}

private[zio] object ZioSplitMember {

  // 参加していなければ、通知する相手は居ません
  private def intra(platform: ZioPlatform)(
      notify: IntraPlatform => Task[Unit]
  ): Task[Unit] =
    platform.intra.fold(ZIO.unit)(notify)

  private final class Proxy(
      platform: ZioPlatform,
      context: AgentContext,
      engine: ZioEngine
  ) extends SplitMember.Proxy {

    // FrontEnd が送った順を保つので、渡し終えてから返します
    def send(message: AclMessage): Unit = {
      engine.now(context.send(message))
    }

    def subscribe(topic: AgentId, registered: Boolean): Future[Unit] =
      engine.future(
        if (registered) context.register(topic) else context.deregister(topic)
      )

    def stop(): Unit = {
      engine.future(platform.kill(context.id.localName))
      ()
    }
  }
}
