package io.github.kijuky.jade.common.http

import io.github.kijuky.jade.common.acl.AclCodec
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.security.crypto.Sealed

import java.nio.charset.StandardCharsets
import java.time.Instant

/** HTTP の MTP（FIPA SC00084）で送る、エンベロープとメッセージの 2 つの部分です。送受信の仕方は、実行環境ごとに書きます。 */
private[jade] object HttpMessage {

  /** エンベロープの部分の `Content-Type` です。 */
  val EnvelopeType = "application/xml; charset=UTF-8"

  /** メッセージの部分の `Content-Type` です。ACL の表現の名前は MIME の型の形ではないので、JADE も使う application/text にします。 */
  val PayloadType = "application/text; charset=UTF-8"

  /** `to` に送る、エンベロープとメッセージの部分を作ります。保護されたメッセージは、JADE-S と同じく、本文とエンベロープの項目に分けます。 */
  def encode(
      to: AgentId,
      message: AclMessage,
      date: Instant
  ): Seq[(String, Array[Byte])] = {
    val secured = Sealed.of(message)
    val payload =
      secured.fold(AclCodec.encode(message).getBytes(StandardCharsets.UTF_8))(
        _.payload
      )
    val properties =
      secured.toSeq.flatMap(found => {
        Seq(
          (Sealed.SecurityProperty, "serialized", found.security),
          (Sealed.CertificateProperty, "byte", found.certificate)
        ).filter((_, _, value) => value.nonEmpty)
      })
    val envelope =
      Envelope(Seq(to), message.sender, StandardCharsets.UTF_8, properties)
    val xml = envelope.encode(AclCodec.representation, payload.length, date)
    Seq(
      EnvelopeType -> xml.getBytes(StandardCharsets.UTF_8),
      PayloadType -> payload
    )
  }

  /** 1 つ目の部分がエンベロープ、2 つ目がメッセージです。メッセージと、エンベロープの宛先を返します。 */
  def decode(
      parts: Seq[Array[Byte]]
  ): Either[String, (AclMessage, Seq[AgentId])] =
    parts match {
      case Seq(xml, payload) =>
        for {
          envelope <- Envelope.decode(xml)
          message <- message(envelope, payload)
        } yield (message, envelope.to)
      case _ => Left("expected an envelope and a message")
    }

  /** HTTP リクエストの `Content-Type` と本文から、メッセージと、エンベロープの宛先を取り出します。 */
  def decode(
      contentType: Option[String],
      body: Array[Byte]
  ): Either[String, (AclMessage, Seq[AgentId])] =
    for {
      kind <- contentType.toRight("no content type")
      boundary <- Multipart.boundaryOf(kind).toRight(s"not multipart: $kind")
      parts <- Multipart.decode(boundary, body)
      received <- decode(parts)
    } yield received

  // エンベロープに `X-security` があれば、本文は読まず、配るときに確かめて開きます
  private def message(
      envelope: Envelope,
      payload: Array[Byte]
  ): Either[String, AclMessage] = {
    val charset = envelope.payloadEncoding
    def property(name: String) =
      envelope.properties.collectFirst({ case (`name`, _, value) => value })
    property(Sealed.SecurityProperty).fold(
      AclCodec.decode(String(payload, charset), charset)
    )(security => {
      val certificate =
        property(Sealed.CertificateProperty).getOrElse(Array.emptyByteArray)
      val received =
        Sealed(
          payload,
          security,
          certificate,
          AclCodec.representation,
          charset
        )
      Right(received.message(envelope.from, envelope.to))
    })
  }
}
