package io.github.kijuky.jade.pekko.delivery

import io.github.kijuky.jade.common.delivery.DeliveryFailure
import io.github.kijuky.jade.common.local.IntraPlatform
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.Topic
import io.github.kijuky.jade.pekko.http.HttpTransport
import io.github.kijuky.jade.pekko.local.LocalDirectory
import io.github.kijuky.jade.pekko.mtp.Mtps

/** エージェントが送ったメッセージを、宛先に応じた経路で配ります。 */
private[pekko] final class Router(
    platformName: PlatformName,
    local: LocalDirectory,
    intra: Option[IntraPlatform],
    http: HttpTransport,
    mtps: Mtps
) {

  /** 届けられなかったことを、`ams` から送信者に返します。 */
  def bounce(
      message: AclMessage,
      ams: AgentId,
      receiver: AgentId,
      reason: String
  ): Unit =
    DeliveryFailure
      .of(message, ams, s"${receiver.name}: $reason")
      .foreach(notice => route(notice, notice.receivers))

  def route(message: AclMessage): Unit = {
    route(message, message.receivers)
  }

  /** `receivers` だけに配ります。メッセージの宛先は変えません。 */
  def route(message: AclMessage, receivers: Seq[AgentId]): Unit = {
    receivers.foreach(receiver => {
      if (Topic.isTopic(receiver)) publish(message, receiver)
      else if (receiver.platformName.forall(_.equalsIgnoreCase(platformName)))
        deliver(message, receiver)
      else forward(message, receiver)
    })
  }

  // 登録したエージェントが居なければ、そのまま捨てます
  private def publish(message: AclMessage, topic: AgentId): Unit = {
    // JADE と同じく、届かなくても失敗は通知しません
    val quiet =
      message.userParameters.updated(DeliveryFailure.IgnoreFailure, "true")
    val copy = message.copy(userParameters = quiet)
    local.topics.interested(topic.localName).foreach(deliver(copy, _))
  }

  /** このプラットフォームのエージェントに配ります。ほかのコンテナーに居れば、そちらに送ります。 */
  def deliver(message: AclMessage, receiver: AgentId): Unit = {
    if (!local.deliver(message, receiver)) {
      intra.fold(local.undeliverable(message, receiver, "not found"))(
        _.send(message, receiver)
      )
    }
  }

  /** 別のプラットフォームに、HTTP か、足した MTP で送ります。 */
  def forward(message: AclMessage, receiver: AgentId): Unit = {
    val urls =
      receiver.addresses.filter(url => {
        url.startsWith("http:") || url.startsWith("https:")
      })
    val failed: String => Unit = local.undeliverable(message, receiver, _)
    if (urls.nonEmpty) http.send(urls, receiver, message)(failed)
    else if (!mtps.send(receiver.addresses, receiver, message)(failed))
      failed("no address to send to")
  }
}
