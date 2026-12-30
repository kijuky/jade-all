package io.github.kijuky.jade.common.security.serialization

import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.serialization.Serialized

import scala.util.Try

/** JADE-S の `SecurityData` です。署名では `data` が署名、暗号化では包んだ鍵です。
  *
  * @param principal 署名では送信者、暗号化では受け取る相手の名前です
  * @param publicKey その公開鍵を X.509 の形にしたものです
  */
private[jade] final case class SecurityData(
    algorithm: String,
    size: Int,
    data: Array[Byte],
    principal: String,
    publicKey: Array[Byte]
)

/** エンベロープの `X-security` に入る、JADE-S の `SecurityObject[]` です。 */
private[jade] final case class SecurityObjects(
    signature: Option[SecurityData],
    encryption: Option[SecurityData],
    conversationId: ConversationId
)

private[jade] object SecurityObjects {

  /** エンベロープのユーザー定義の項目の名前です。 */
  val Name = "X-security"

  // 保護の区分です。番号は JADE-S の `SecurityObject` の種類です
  private enum Protected(val number: Int) {
    case Sign extends Protected(1)
    case Encrypt extends Protected(2)
  }

  private val ObjectClass = "jade.domain.FIPAAgentManagement.SecurityObject"
  private val DataClass = "jade.security.util.SecurityData"
  private val PrincipalClass = "jade.security.impl.JADEPrincipalImpl"
  private val SdsiClass = "jade.security.impl.SDSINameImpl"

  private val TextType = "Ljava/lang/String;"

  def encode(objects: SecurityObjects): Array[Byte] = {
    val items =
      Seq(
        Protected.Sign -> objects.signature,
        Protected.Encrypt -> objects.encryption
      )
        .flatMap((kind, found) => {
          found.map(entry(kind, _, objects.conversationId))
        })
    Serialized.write(
      Serialized.Items(
        ClassName(s"[L$ObjectClass;"),
        6519687774633701435L,
        items
      )
    )
  }

  def decode(data: Array[Byte]): SecurityObjects = {
    val items =
      Serialized.read(data) match {
        case Serialized.Items(_, _, found) => found
        case _                             => sys.error("not an array")
      }
    def find(kind: Protected) =
      items.find(_.field("type") match {
        case Serialized.Integer(found) => found == kind.number
        case _                         => false
      })
    SecurityObjects(
      find(Protected.Sign).map(securityData),
      find(Protected.Encrypt).map(securityData),
      ConversationId(items.headOption.fold("")(_.field("convId").text))
    )
  }

  /** JADE-S のユーザーの principal を、シリアライズした形にします。 */
  def principal(user: UserName): Array[Byte] =
    Serialized.write(principalOf(user, Serialized.Null))

  /** 所有者の証明（`OwnershipCertificate`）を、シリアライズした形にします。JADE-S は、所有者だけを使います。 */
  def ownership(owned: String, owner: UserName): Array[Byte] = {
    def none(signature: String, field: String) =
      (signature, field, Serialized.Null)
    val principalType = "Ljade/security/JADEPrincipal;"
    val dateType = "Ljava/util/Date;"
    val certificate =
      Serialized.Extended(
        Seq(
          Serialized.Declared(
            "jade.core.security.authentication.OwnershipCertificate",
            6332142140161479145L,
            Nil
          ),
          Serialized.Declared(
            "jade.core.security.authentication.GroupCertificate",
            -295033571643201250L,
            Seq((principalType, "group", principalOf(owner, Serialized.Null)))
          ),
          Serialized.Declared(
            "jade.security.impl.BasicCertificateImpl",
            5003306043108126951L,
            Seq(
              ("J", "serial", Serialized.LongInteger(0)),
              none(principalType, "initiator"),
              none(principalType, "issuer"),
              none(dateType, "notAfter"),
              none(dateType, "notBefore"),
              none("Ljade/util/leap/ArrayList;", "permissions"),
              none("Ljade/security/util/SecurityData;", "signature"),
              (principalType, "subject", principalOf(owned, Serialized.Null))
            )
          )
        )
      )
    Serialized.write(certificate)
  }

  /** シリアライズした principal の名前です。 */
  def principalName(data: Array[Byte]): Option[String] =
    Try(Serialized.read(data).field("name").text).toOption.filter(_.nonEmpty)

  private def principalOf(name: String, sdsi: Serialized): Serialized =
    Serialized.Instance(
      ClassName(PrincipalClass),
      -6366709038925475173L,
      Seq(
        (TextType, "name", Serialized.Text(name)),
        ("Ljade/security/SDSIName;", "sdsiName", sdsi)
      )
    )

  private def optional(text: String): Serialized =
    if (text.isEmpty) Serialized.Null else Serialized.Text(text)

  private def entry(
      kind: Protected,
      data: SecurityData,
      conversationId: ConversationId
  ): Serialized = {
    val sdsi =
      Serialized.Instance(
        ClassName(SdsiClass),
        1245077353259875964L,
        Seq(
          (TextType, "algorithm", Serialized.Text("RSA")),
          ("[B", "encoded", Serialized.Bytes(data.publicKey)),
          (TextType, "format", Serialized.Text("X.509")),
          (
            "[Ljava/lang/String;",
            "name",
            Serialized.Items(
              ClassName("[Ljava.lang.String;"),
              -5921575005990323385L,
              Seq(Serialized.Text("."))
            )
          )
        )
      )
    val inner =
      Serialized.Instance(
        ClassName(DataClass),
        -2970274786502448339L,
        Seq(
          ("I", "size", Serialized.Integer(data.size)),
          (TextType, "algorithm", Serialized.Text(data.algorithm)),
          ("[B", "data", Serialized.Bytes(data.data)),
          (
            "Ljade/security/JADEPrincipal;",
            "key",
            principalOf(data.principal, sdsi)
          )
        )
      )
    // `encoded` は、SecurityData をもう一度シリアライズしたバイト列です
    Serialized.Instance(
      ClassName(ObjectClass),
      -5617088937906907460L,
      Seq(
        ("I", "type", Serialized.Integer(kind.number)),
        (TextType, "convId", optional(conversationId)),
        (
          "Ljava/lang/Object;",
          "encoded",
          Serialized.Bytes(Serialized.write(inner))
        ),
        // 中身のエンコーディングの名前です。JADE-S はこの名前で、読み方を選びます
        (TextType, "format", Serialized.Text("JADE"))
      )
    )
  }

  private def securityData(item: Serialized): SecurityData = {
    val inner =
      item.field("encoded") match {
        case Serialized.Bytes(found) => Serialized.read(found)
        case _                       => sys.error("no security data")
      }
    def bytes(value: Serialized) =
      value match {
        case Serialized.Bytes(found) => found
        case _                       => sys.error("no bytes")
      }
    val principal = inner.field("key")
    SecurityData(
      inner.field("algorithm").text,
      inner.field("size") match {
        case Serialized.Integer(found) => found
        case _                         => 0
      },
      bytes(inner.field("data")),
      principal.field("name").text,
      bytes(principal.field("sdsiName").field("encoded"))
    )
  }
}
