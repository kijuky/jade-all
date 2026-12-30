package io.github.kijuky.jade.common.security.crypto

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.security.serialization.SecurityObjects
import scodec.bits.ByteVector

import java.nio.charset.Charset
import java.nio.charset.StandardCharsets
import scala.PartialFunction
import scala.util.Try

/** 保護されたメッセージの中身です。通信路では、本文とエンベロープの項目に分けて送ります。
  *
  * @param payload ACL の文字列表現です。暗号化していれば、その暗号文です
  * @param security `X-security` の中身です
  * @param certificate 送信者の鍵の証明です。同じプラットフォームの間だけで使い、無ければ空です
  * @param representation 本文の ACL の表現です。空なら、LEAP の形です
  * @param charset 本文の文字エンコーディングです
  */
private[jade] final case class Sealed(
    payload: Array[Byte],
    security: Array[Byte],
    certificate: Array[Byte],
    representation: String,
    charset: Charset
) {

  /** コンテナーの中では、1 通のメッセージにまとめて扱います。中の項目は見せないので、外側には宛先と送信者だけを残します。 */
  def message(sender: Option[AgentId], receivers: Seq[AgentId]): AclMessage =
    AclMessage(Performative.Inform, receivers, "").copy(
      sender = sender,
      userParameters = Map(Sealed.Mark -> "true"),
      byteContent =
        Some(
          ByteVector(
            Cryptography.pack(
              Seq(payload, security, certificate) ++
                Seq(representation, charset.name).map(
                  _.getBytes(StandardCharsets.US_ASCII)
                )
            )
          )
        )
    )
}

private[jade] object Sealed {
  private val Mark = "JADE-sealed"

  /** エンベロープのユーザー定義の項目の名前です。 */
  val SecurityProperty: String = SecurityObjects.Name
  val CertificateProperty = "X-jade-on-pekko-certificate"

  def isSealed(message: AclMessage): Boolean =
    message.userParameters.get(Mark).contains("true")

  def of(message: AclMessage): Option[Sealed] =
    message.byteContent
      .filter(_ => isSealed(message))
      .flatMap(packed => {
        Try(Cryptography.unpack(packed.toArray))
          .map(PartialFunction.condOpt(_) {
            case Seq(payload, security, certificate, representation, charset) =>
              Sealed(
                payload,
                security,
                certificate,
                String(representation, StandardCharsets.US_ASCII),
                Charset.forName(String(charset, StandardCharsets.US_ASCII))
              )
          })
          .toOption
          .flatten
      })
}
