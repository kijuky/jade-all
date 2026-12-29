package io.github.kijuky.jade.scaladsl

import jade.core.AID
import jade.lang.acl.ACLMessage
import jade.lang.acl.MessageTemplate

/** 受け取るメッセージの条件です。`&&`、`||`、`!` で組み合わせます。 */
object Template {
  val all: MessageTemplate = MessageTemplate.MatchAll()

  def performative(performative: Performative): MessageTemplate =
    MessageTemplate.MatchPerformative(performative.code)

  def protocol(protocol: Protocol): MessageTemplate =
    MessageTemplate.MatchProtocol(protocol.fipaName)

  def ontology(ontology: String): MessageTemplate =
    MessageTemplate.MatchOntology(ontology)

  def conversationId(conversationId: String): MessageTemplate =
    MessageTemplate.MatchConversationId(conversationId)

  def inReplyTo(replyWith: String): MessageTemplate =
    MessageTemplate.MatchInReplyTo(replyWith)

  def sender(sender: AID): MessageTemplate =
    MessageTemplate.MatchSender(sender)

  def matching(predicate: ACLMessage => Boolean): MessageTemplate =
    // (_) を外すと、Java の MatchExpression に変換されなくなります
    MessageTemplate(
      predicate(_)
    ) // scalafix:ok DisableSyntax.redundantPlaceholder
}

extension (template: MessageTemplate) {
  def &&(other: MessageTemplate): MessageTemplate =
    MessageTemplate.and(template, other)

  def ||(other: MessageTemplate): MessageTemplate =
    MessageTemplate.or(template, other)

  def unary_! : MessageTemplate =
    MessageTemplate.not(template)
}
