package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.ReplyId

/** 受け取るメッセージの条件です。JADE の `MessageTemplate` に当たります。
  *
  * [[AgentContext.receive]] に渡すと、条件に合うメッセージだけを取り出します。合わないメッセージは、メールボックスに残ります。
  */
final case class MessageTemplate(matches: AclMessage => Boolean) {

  /** どちらの条件にも合います。 */
  def &&(other: MessageTemplate): MessageTemplate =
    MessageTemplate(message => matches(message) && other.matches(message))

  /** どちらかの条件に合います。 */
  def ||(other: MessageTemplate): MessageTemplate =
    MessageTemplate(message => matches(message) || other.matches(message))

  /** 条件に合いません。 */
  def unary_! : MessageTemplate =
    MessageTemplate(message => !matches(message))
}

object MessageTemplate {

  /** どのメッセージにも合います。 */
  val any: MessageTemplate = MessageTemplate(_ => true)

  def performative(performative: Performative): MessageTemplate =
    MessageTemplate(_.performative == performative)

  def conversationId(id: ConversationId): MessageTemplate =
    MessageTemplate(_.conversationId == id)

  /** `in-reply-to` が `id` の返信に合います。 */
  def inReplyTo(id: ReplyId): MessageTemplate =
    MessageTemplate(_.inReplyTo == id)

  /** 送信者の名前で比べます。JADE と同じく、大文字と小文字は区別しません。 */
  def sender(agent: AgentId): MessageTemplate =
    MessageTemplate(_.sender.exists(_.name.equalsIgnoreCase(agent.name)))

  def ontology(ontology: String): MessageTemplate =
    MessageTemplate(_.ontology == ontology)

  def protocol(protocol: String): MessageTemplate =
    MessageTemplate(_.protocol == protocol)
}
