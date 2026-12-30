package io.github.kijuky.jade.common.model

import scodec.bits.ByteVector

import java.time.Instant

/** FIPA ACL のメッセージです。空の文字列と `None` の項目は、設定されていないことを表します。
  *
  * @param byteContent バイト列の内容です。指定すると、`content` の代わりに送ります
  */
final case class AclMessage(
    performative: Performative,
    sender: Option[AgentId],
    receivers: Seq[AgentId],
    replyTo: Seq[AgentId],
    content: String,
    language: String,
    encoding: String,
    ontology: String,
    protocol: String,
    conversationId: ConversationId,
    replyWith: ReplyId,
    inReplyTo: ReplyId,
    replyBy: Option[Instant],
    userParameters: Map[String, String],
    byteContent: Option[ByteVector]
) {

  /** 返信を作ります。宛先は `replyTo` があればそちら、無ければ送信者です。 */
  def reply(performative: Performative): AclMessage =
    reply(performative, "")

  def reply(performative: Performative, content: String): AclMessage =
    AclMessage(
      performative,
      if (replyTo.nonEmpty) replyTo else sender.toSeq,
      content
    ).copy(
      language = language,
      encoding = encoding,
      ontology = ontology,
      protocol = protocol,
      conversationId = conversationId,
      inReplyTo = replyWith
    )
}

object AclMessage {

  /** どの項目も設定していないメッセージです。ほかの項目は `copy` で入れます。 */
  def apply(performative: Performative): AclMessage =
    AclMessage(performative, Nil, "")

  def apply(
      performative: Performative,
      receivers: Seq[AgentId],
      content: String
  ): AclMessage =
    AclMessage(
      performative,
      None,
      receivers,
      Nil,
      content,
      "",
      "",
      "",
      "",
      ConversationId(""),
      ReplyId(""),
      ReplyId(""),
      None,
      Map.empty,
      None
    )
}
