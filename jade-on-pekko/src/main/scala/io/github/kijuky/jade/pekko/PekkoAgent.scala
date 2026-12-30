package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.security.crypto.Protection
import org.apache.pekko.actor.typed.Behavior

import scala.concurrent.Future

/** エージェントが、自分の ID を知り、メッセージを送るためのものです。 */
final class AgentContext private[pekko] (
    val id: AgentId,
    route: (AclMessage, Protection) => Unit,
    subscribe: (AgentId, Boolean) => Future[Unit]
) {

  /** 自分を送信者にして、すべての宛先に送ります。 */
  def send(message: AclMessage): Unit = {
    send(message, Protection.none)
  }

  /** 署名や暗号化をして送ります。[[PekkoPlatform.useKeys]] を済ませてから使います。 */
  def send(message: AclMessage, protection: Protection): Unit = {
    route(message.copy(sender = Some(id)), protection)
  }

  /** [[io.github.kijuky.jade.common.model.Topic]] に登録します。すべてのコンテナーに通知し終えると完了します。 */
  def register(topic: AgentId): Future[Unit] =
    subscribe(topic, true)

  /** 登録を外します。 */
  def deregister(topic: AgentId): Future[Unit] =
    subscribe(topic, false)
}

/** エージェントの定義です。起動するたびに `setup` を呼んで、Pekko の `Behavior` を作ります。 */
final class PekkoAgent(
    private[pekko] val setup: AgentContext => Behavior[AclMessage]
)
