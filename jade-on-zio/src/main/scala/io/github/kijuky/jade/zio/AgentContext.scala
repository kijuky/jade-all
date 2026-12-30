package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ReplyId
import io.github.kijuky.jade.common.security.crypto.Protection
import zio.Duration
import zio.Random
import zio.Task
import zio.UIO
import zio.ZIO

/** エージェントが、自分の ID を知り、メッセージを送り、受け取るためのものです。 */
final class AgentContext private[zio] (
    val id: AgentId,
    mailbox: Mailbox,
    route: (AclMessage, Protection) => UIO[Unit],
    subscribe: (AgentId, Boolean) => Task[Unit],
    observer: Observer
) {

  /** 自分を送信者にして、すべての宛先に送ります。届かなかった宛先は、JADE と同じく AMS の FAILURE で通知します。 */
  def send(message: AclMessage): UIO[Unit] =
    send(message, Protection.none)

  /** 署名や暗号化をして送ります。[[ZioPlatform.useKeys]] を済ませてから使います。 */
  def send(message: AclMessage, protection: Protection): UIO[Unit] =
    route(message.copy(sender = Some(id)), protection)

  /** [[io.github.kijuky.jade.common.model.Topic]] に登録します。すべてのコンテナーに通知し終えると完了します。
    *
    * 登録は、エージェントが終わると外れます。
    */
  def register(topic: AgentId): Task[Unit] =
    subscribe(topic, true)

  /** 登録を外します。 */
  def deregister(topic: AgentId): Task[Unit] =
    subscribe(topic, false)

  /** 次のメッセージを受け取ります。届くまで待ちます。 */
  def receive: UIO[AclMessage] =
    receive(MessageTemplate.any)

  /** `template` に合うメッセージを受け取ります。合わないメッセージは、メールボックスに残ります。 */
  def receive(template: MessageTemplate): UIO[AclMessage] =
    mailbox.take(template).tap(received)

  /** `within` のあいだに届かなければ `None` です。 */
  def receive(
      template: MessageTemplate,
      within: Duration
  ): UIO[Option[AclMessage]] =
    mailbox.take(template, within).tap(ZIO.foreachDiscard(_)(received))

  /** 待たずに受け取ります。合うメッセージが無ければ `None` です。 */
  def poll(template: MessageTemplate): UIO[Option[AclMessage]] =
    mailbox.poll(template).tap(ZIO.foreachDiscard(_)(received))

  // Introspector がエージェントを見ていれば、受け取ったことを通知します
  private def received(message: AclMessage): UIO[Unit] =
    observer.observed(PlatformEvent.MessageReceived(message, id), message)

  /** `reply-with` を付けて送り、その返信を待ちます。`within` のあいだに返らなければ `None` です。 */
  def ask(message: AclMessage, within: Duration): UIO[Option[AclMessage]] =
    Random.nextUUID.flatMap(uuid => {
      val replyWith = ReplyId(s"${id.localName}-$uuid")
      send(message.copy(replyWith = replyWith)) *>
        receive(MessageTemplate.inReplyTo(replyWith), within)
    })

  /** 自分のメールボックスに入れます。時間切れの通知など、自分あての通知に使います。 */
  private[zio] def remind(message: AclMessage): UIO[Unit] =
    mailbox.offer(message)
}
