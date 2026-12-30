// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.codec

import io.github.kijuky.jade.common.acl.AclCodec
import io.github.kijuky.jade.common.jicp.codec.Wire
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.security.crypto.Sealed
import scodec.Attempt
import scodec.Codec
import scodec.bits.ByteVector
import scodec.codecs

import java.nio.charset.Charset
import scala.util.Try

/** コマンドに入る ACL のメッセージの形です。 */
private[jade] object MessageCodecs {

  // 本体、エンベロープ、AMS の失敗の通知かどうか、追跡用の ID の順です
  lazy val codec: Codec[AclMessage] =
    (codecs.variableSizeBytes(codecs.int32, codecs.bytes) :: codecs.lazily(
      ValueCodecs.value
    ) :: Wire.absent :: codecs.lazily(
      ValueCodecs.value
    ))
      .exmap(
        (payload, envelope, _, _) => {
          message(envelope, payload)
        },
        message => {
          // 保護されたメッセージは、JADE-S と同じく、本文とエンベロープの項目に分けます
          Sealed
            .of(message)
            .fold(
              LeapAcl.message
                .encode(message)
                .map(bits => (bits.toByteVector, Value.Null, (), Value.Null))
            )(found => Attempt.successful(secured(message, found)))
        }
      )

  /** まとめて送るメッセージの 1 通です。前に付く送信者は、メッセージにもあるので使いません。 */
  lazy val sent: Codec[AclMessage] =
    (LeapAgent.codec :: codec).xmap(
      (_, message) => message,
      message => (message.sender.getOrElse(AgentId("")), message)
    )

  private def secured(message: AclMessage, found: Sealed) = {
    val certificate =
      Option.when(found.certificate.nonEmpty)(
        Sealed.CertificateProperty ->
          Value.Bytes(ByteVector(found.certificate))
      )
    val envelope =
      Value.Envelope(
        found.representation,
        found.charset.name,
        message.receivers,
        message.sender,
        (Sealed.SecurityProperty ->
          Value.Serialized(ByteVector(found.security))) +: certificate.toSeq
      )
    (ByteVector(found.payload), envelope, (), Value.Null)
  }

  /** 本体を、エンベロープに書かれた表現で読みます。エンベロープが無ければ LEAP の形です。 エンベロープに `X-security` があれば、本文は読まず、配るときに確かめて開きます。
    */
  def message(envelope: Value, payload: ByteVector): Attempt[AclMessage] =
    envelope match {
      case found: Value.Envelope =>
        val properties = found.properties.toMap
        properties.get(Sealed.SecurityProperty) match {
          case Some(Value.Serialized(security)) =>
            val certificate =
              properties.get(Sealed.CertificateProperty) match {
                case Some(Value.Bytes(data)) => data.toArray
                case _                       => Array.emptyByteArray
              }
            Attempt
              .fromTry(Try(Charset.forName(found.encoding)))
              .map(charset => {
                Sealed(
                  payload.toArray,
                  security.toArray,
                  certificate,
                  found.representation,
                  charset
                ).message(found.from, found.to)
              })
          case _ if found.representation == AclCodec.representation =>
            AclCodec
              .decode(String(payload.toArray, found.encoding))
              .fold(Wire.fail, Attempt.successful)
          case _ => LeapAcl.message.decodeValue(payload.bits)
        }
      case _ => LeapAcl.message.decodeValue(payload.bits)
    }
}
