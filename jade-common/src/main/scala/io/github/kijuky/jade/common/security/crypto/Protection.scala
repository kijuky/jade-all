package io.github.kijuky.jade.common.security.crypto

import io.github.kijuky.jade.common.model.AclMessage

import java.security.KeyFactory
import java.security.PublicKey
import java.security.spec.X509EncodedKeySpec
import java.util.Base64
import scala.util.Try

/** 送るときに求める保護です。JADE-S の `setUseSignature` と `setUseEncryption` にあたります。 */
final case class Protection(sign: Boolean, encrypt: Boolean) {
  def isEmpty: Boolean =
    !sign && !encrypt
}

/** 受け取ったメッセージの保護を調べます。この項目は、受け取る側のコンテナーが確かめて付けます。 */
object Protection {
  val none: Protection = Protection(false, false)

  private[jade] val SignedBy = "JADE-signed-by"
  private[jade] val SignerKey = "JADE-signer-key"
  private[jade] val Encrypted = "JADE-encrypted"

  private[jade] val Marks = Seq(SignedBy, SignerKey, Encrypted)

  /** 署名者と確かめられた送信者の名前です。署名が無いか、鍵の所有者を確かめられなければ `None` です。
    *
    * 同じプラットフォームの jade-on-pekko の送信者はメインコンテナーの証明で、ほかの送信者（JADE-S のエージェントを含みます）は
    * `trust` した鍵で確かめます。
    *
    * 参加するコンテナーは信頼する前提です。メインコンテナーは依頼元を問わず証明を出すので、参加したコンテナーが他の名前を使うことは、署名でも見分けられません。
    */
  def signer(message: AclMessage): Option[String] =
    message.userParameters.get(SignedBy)

  /** 正しい署名が付いていたかどうかです。JADE-S の `getUseSignature` にあたります。
    *
    * 鍵の所有者は問いません。送信者を信じる判断には [[signer]] を使ってください。
    */
  def signed(message: AclMessage): Boolean =
    message.userParameters.contains(SignerKey)

  /** 署名を確かめた公開鍵です。JADE-S の `getPrincipal(msg)` にあたり、`trust` に渡せます。 */
  def signerKey(message: AclMessage): Option[PublicKey] =
    message.userParameters
      .get(SignerKey)
      .flatMap(encoded => {
        Try(
          KeyFactory
            .getInstance("RSA")
            .generatePublic(
              X509EncodedKeySpec(Base64.getDecoder.decode(encoded))
            )
        ).toOption
      })

  /** 暗号化して送られてきたかどうかです。 */
  def encrypted(message: AclMessage): Boolean =
    message.userParameters.get(Encrypted).contains("true")
}

/** 鍵と署名と暗号の方式です。名前は Java の標準の名前です。
  *
  * @param asymmetric 鍵の組の方式です。暗号化は RSA だけが使えます
  * @param symmetric 本文を暗号化する方式です。`AES` のような名前だけなら JADE-S と同じ使い方（ECB と PKCS1）で、 `AES/GCM/NoPadding`
  *   のように指定すると、鍵は OAEP で包みます
  * @param signature 署名の方式です
  */
final case class Algorithms(
    asymmetric: String,
    asymmetricKeySize: Int,
    symmetric: String,
    symmetricKeySize: Int,
    signature: String
)

object Algorithms {

  /** jade-on-pekko どうしで使う方式です。オリジナルの JADE-S は、この暗号化を読めません。 */
  val standard: Algorithms =
    Algorithms("RSA", 2048, "AES/GCM/NoPadding", 128, "SHA256withRSA")

  /** オリジナルの JADE-S と暗号化をやり取りする方式です。ECB は本文の繰り返しが暗号文に現れるので、必要なときだけ使います。
    *
    * 鍵は、JADE-S の初期値の 512 ビットでなく 2048 ビットにしています。
    */
  val jadeS: Algorithms = Algorithms("RSA", 2048, "AES", 128, "SHA1withRSA")
}
