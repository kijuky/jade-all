package io.github.kijuky.jade.scaladsl

import jade.core.AID
import jade.lang.acl.ACLMessage

import java.time.Instant
import scala.jdk.CollectionConverters.*

// JADE は未設定の項目を null で返すので、Option にして返します
extension (message: ACLMessage) {
  def performative: Option[Performative] =
    Performative.of(message.getPerformative)

  def protocol: Option[Protocol] =
    Option(message.getProtocol).flatMap(Protocol.of)

  def content: Option[String] =
    Option(message.getContent)

  def sender: Option[AID] =
    Option(message.getSender)

  def receivers: Seq[AID] =
    message.getAllReceiver.toSeq[AID]

  def ontology: Option[String] =
    Option(message.getOntology)

  def language: Option[String] =
    Option(message.getLanguage)

  def conversationId: Option[String] =
    Option(message.getConversationId)

  def replyBy: Option[Instant] =
    Option(message.getReplyByDate).map(_.toInstant)

  def userParameters: Map[String, String] =
    message.getAllUserDefinedParameters.asScala.map(_ -> _).toMap

  // 以下は、このメッセージを書き換えて返します
  def withReceivers(receivers: Seq[AID]): ACLMessage = {
    receivers.foreach(message.addReceiver)
    message
  }

  def withContent(content: String): ACLMessage = {
    message.setContent(content)
    message
  }

  def withProtocol(protocol: Protocol): ACLMessage = {
    message.setProtocol(protocol.fipaName)
    message
  }

  def withOntology(ontology: String): ACLMessage = {
    message.setOntology(ontology)
    message
  }

  def withLanguage(language: String): ACLMessage = {
    message.setLanguage(language)
    message
  }

  def withConversationId(conversationId: String): ACLMessage = {
    message.setConversationId(conversationId)
    message
  }

  /** このメッセージへの返信を作ります。宛先と会話の ID などは JADE が引き継ぎます。 */
  def reply(performative: Performative): ACLMessage =
    message.createReply(performative.code)

  def reply(performative: Performative, content: String): ACLMessage = {
    val reply = message.createReply(performative.code)
    Option.when(content.nonEmpty)(content).foreach(reply.setContent)
    reply
  }
}
