package io.github.kijuky.jade.zio.jicp

import io.github.kijuky.jade.common.delivery.Outboxes
import io.github.kijuky.jade.common.local.AgentControl
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.local.Topics
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.security.crypto.Keyring
import io.github.kijuky.jade.zio.Assembly
import io.github.kijuky.jade.zio.Residents
import io.github.kijuky.jade.zio.ZioAgentProvider
import io.github.kijuky.jade.zio.ZioPlatform
import zio.Duration
import zio.Promise
import zio.UIO
import zio.ZIO

import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.Future

/** ほかのコンテナーから、このコンテナーのエージェントに配り、操作するためのインターフェースです。
  *
  * プラットフォームは、メインコンテナーに参加してからできあがるので、できあがるまで `platform` で待ちます。
  * 分割コンテナーは、`adjust` で、エージェントの作成などを FrontEnd に回します。
  */
private[zio] final class ContainerAgents(
    present: Residents,
    val topics: Topics,
    keyring: AtomicReference[Option[Keyring]],
    platform: Promise[Nothing, ZioPlatform],
    http: String,
    engine: ZioEngine,
    adjust: AgentControl => AgentControl
) extends LocalAgents {

  // できあがるまで待つことがあるので、呼び出し元の接続は止めずに、宛先ごとに届いた順で送ります
  private val outboxes = Outboxes(engine)

  def deliver(message: AclMessage, receiver: AgentId): Boolean =
    engine.now(
      Assembly.deliverLocally(present, keyring, bounce, posted)(
        receiver,
        message
      )
    )

  // 渡せたのは、プラットフォームができあがった後です
  private def posted(message: AclMessage, receiver: AgentId): UIO[Unit] =
    ready
      .flatMap(found => {
        found.observer.observed(
          PlatformEvent.MessagePosted(message, receiver),
          message
        )
      })
      .ignore

  // できあがる前のイベントは、通知する相手が居ないので捨てます
  private def ready: ZIO[Any, Option[Nothing], ZioPlatform] =
    platform.poll.some.flatten

  private def bounce(
      message: AclMessage,
      receiver: AgentId,
      reason: String
  ): UIO[Unit] =
    platform.await.flatMap(_.router.bounce(message, receiver, reason))

  def undeliverable(
      message: AclMessage,
      receiver: AgentId,
      reason: String
  ): Unit = {
    // 通知する相手は送信者です。溜まりすぎたら、ログにだけ出力して捨てます
    outboxes.execute(message.sender.fold("")(_.name), _ => ())(() => {
      engine.future(bounce(message, receiver, reason))
    })
  }

  def warn(problem: String): Unit = {
    engine.warn(problem)
  }

  def residents: Seq[LocalName] =
    engine.now(present.names).map(LocalName.apply)

  def publish(event: PlatformEvent): Unit = {
    engine.now(ready.flatMap(_.observer.publish(event)).ignore)
  }

  def routeOut(message: AclMessage, receiver: AgentId): Unit = {
    outboxes.execute(receiver.name, undeliverable(message, receiver, _))(() => {
      engine.future(
        platform.await.flatMap(_.router.deliver(message, Seq(receiver)))
      )
    })
  }

  def httpAddress: Future[String] =
    Future.successful(http)

  def control: Future[AgentControl] =
    engine.future(
      platform.await.map(found => {
        adjust(ContainerAgents.Control(found, engine))
      })
    )
}

private[zio] object ContainerAgents {

  /** メインコンテナーからの管理のコマンドを、このコンテナーのエージェントに反映します。 */
  final class Control(platform: ZioPlatform, engine: ZioEngine)
      extends AgentControl {

    def kill(localName: LocalName): Future[Boolean] =
      engine.future(platform.kill(localName))

    def suspend(localName: LocalName): Future[Boolean] =
      engine.future(platform.suspend(localName, true))

    def resume(localName: LocalName): Future[Boolean] =
      engine.future(platform.suspend(localName, false))

    def create(
        localName: LocalName,
        className: ClassName,
        arguments: Seq[String]
    ): Future[Unit] =
      engine.future(
        ZIO
          .fromOption(
            ZioAgentProvider.create(
              className,
              arguments,
              getClass.getClassLoader
            )
          )
          .orElseFail(
            IllegalArgumentException(s"$className is not a ZioAgentProvider")
          )
          .flatMap(platform.spawn(localName, _))
          .unit
      )

    // コマンドへの応答を返してから、エージェントを止めて外れます。コンテナーの Scope は、作った側が閉じます
    def shutdown(): Unit = {
      engine.future(platform.depart.delay(Duration.fromSeconds(1)))
      ()
    }
  }
}
