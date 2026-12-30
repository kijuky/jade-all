package io.github.kijuky.jade.zio.delivery

import io.github.kijuky.jade.common.delivery.DeliveryFailure
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.Topic
import io.github.kijuky.jade.common.model.TransportAddress
import zio.Task
import zio.UIO
import zio.ZIO

/** メッセージを宛先に配ります。このプラットフォームの宛先はメールボックスに入れ、ほかは MTP で送ります。
  *
  * トピック宛てのものは、登録したエージェントに配ります。
  *
  * @param local このコンテナーのエージェントに渡します。居なければ `false` です
  * @param elsewhere このコンテナーに居ない、同じプラットフォームのエージェントに送ります。1 つのコンテナーだけなら無いです
  * @param interested トピックの名前から、登録したエージェントを引きます
  * @param post 相手のアドレスに、使える MTP で送ります。届かなければ失敗します
  */
private[zio] final class Router(
    name: PlatformName,
    ams: AgentId,
    local: (AgentId, AclMessage) => UIO[Boolean],
    elsewhere: Option[(AclMessage, AgentId) => UIO[Unit]],
    interested: String => Seq[AgentId],
    post: (TransportAddress, AgentId, AclMessage) => Task[Unit],
    outboxes: Outboxes
) {

  /** すべての宛先に配ります。 */
  def route(message: AclMessage): UIO[Unit] =
    deliver(message, message.receivers)

  /** MTP で外から届いたメッセージを、エンベロープの宛先のうち、このプラットフォームのものに配ります。
    *
    * このプラットフォームのエージェントは MTP を通らないので、そう名乗る送信者は偽りです。配ると、その名前の所有者の権限で AMS が操作します。
    */
  def receive(message: AclMessage, receivers: Seq[AgentId]): UIO[Unit] =
    message.sender
      .filter(_.claims(name))
      .fold({
        val (here, foreign) = receivers.partition(_.claims(name))
        ZIO.foreachDiscard(foreign)(to => {
          ZIO.logWarning(s"dropped a message for ${to.name}")
        }) *> deliver(message, here)
      })(sender => {
        ZIO.logWarning(s"rejected a message from outside as ${sender.name}")
      })

  /** `receivers` に配ります。 */
  def deliver(message: AclMessage, receivers: Seq[AgentId]): UIO[Unit] =
    ZIO.foreachDiscard(receivers)(deliver(message, _))

  private def deliver(message: AclMessage, to: AgentId): UIO[Unit] =
    if (Topic.isTopic(to)) {
      // 登録したエージェントが居なければ、そのまま捨てます。JADE と同じく、届かなくても失敗は通知しません
      val quiet =
        message.userParameters.updated(DeliveryFailure.IgnoreFailure, "true")
      deliver(
        message.copy(userParameters = quiet),
        interested(to.localName)
      )
    } else if (to.claims(name)) {
      local(to, message).flatMap(found => {
        if (found) ZIO.unit
        else {
          elsewhere.fold(fail(message, s"agent not found: ${to.name}"))(
            _(message, to)
          )
        }
      })
    } else if (to.addresses.isEmpty) fail(message, s"no address: ${to.name}")
    else {
      // 同じ相手への送信は、順番を保ちます
      outboxes.execute(to.name, fail(message, _))(
        firstDelivered(to.addresses, to, message)
          .flatMap(_.fold(ZIO.unit)(fail(message, _)))
      )
    }

  // 順に試し、どれかに届けば `None`、どれにも届かなければ最後の理由です
  private def firstDelivered(
      urls: Seq[TransportAddress],
      to: AgentId,
      message: AclMessage
  ): UIO[Option[String]] =
    urls match {
      case url +: rest =>
        post(url, to, message)
          .as(None)
          .catchAll(error => ZIO.some(s"$url: ${error.getMessage}"))
          .flatMap(failed => {
            if (failed.isEmpty || rest.isEmpty) ZIO.succeed(failed)
            else firstDelivered(rest, to, message)
          })
      case _ => ZIO.some(s"no address: ${to.name}")
    }

  /** `to` に届けられなかったことを、送信者に通知します。 */
  def bounce(message: AclMessage, to: AgentId, reason: String): UIO[Unit] =
    fail(message, s"${to.name}: $reason")

  // 送信者に、JADE と同じ形の FAILURE を返します。AMS が送ったものには返しません
  private def fail(message: AclMessage, reason: String): UIO[Unit] =
    ZIO.logWarning(s"could not deliver: $reason") *>
      DeliveryFailure.of(message, ams, reason).fold(ZIO.unit)(route)
}
