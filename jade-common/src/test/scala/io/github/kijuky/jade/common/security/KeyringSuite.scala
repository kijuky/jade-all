package io.github.kijuky.jade.common.security

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.security.crypto.Algorithms
import io.github.kijuky.jade.common.security.crypto.Cryptography
import io.github.kijuky.jade.common.security.crypto.KeyAuthority
import io.github.kijuky.jade.common.security.crypto.Keyring
import io.github.kijuky.jade.common.security.crypto.Protection
import scodec.bits.ByteVector

import java.nio.charset.StandardCharsets
import scala.collection.concurrent.TrieMap

class KeyringSuite extends munit.FunSuite {
  private val authority = KeyAuthority(Algorithms.standard)
  private val cryptography = Cryptography(Algorithms.standard)
  private val ring =
    Keyring(
      PlatformName("net"),
      Algorithms.standard,
      cryptography.publicKey(authority.publicKey),
      TrieMap.empty
    )

  private def register(name: String): Unit = {
    val keys = cryptography.keyPair()
    ring.add(
      LocalName(name),
      keys,
      authority.certify(LocalName(name), keys.getPublic.getEncoded)
    )
  }

  register("a")
  register("b")

  private val a = AgentId("a@net")
  private val b = AgentId("b@net")
  private val message =
    AclMessage(Performative.Inform, Seq(b), "body").copy(sender = Some(a))

  private def sealedWith(protection: Protection): AclMessage =
    ring.sealing
      .seal(message, protection, ring.publicKeyOf(LocalName("b")).map(b -> _))
      .fold(sys.error, identity)

  test("暗号化した内容は、外から読めない") {
    val made = sealedWith(Protection(false, true))
    assertEquals(made.content, "")
    assert(
      !made.byteContent.getOrElse(
        fail("no content")
      ).decodeUtf8Lenient.contains(
        "body"
      )
    )
    assertEquals(ring.opening.open(made, b).map(_.content), Right("body"))
    // 宛先の鍵が違えば、開けません
    assert(ring.opening.open(made, a).isLeft)
  }

  test("署名したメッセージを書き換えると、開けない") {
    val made = sealedWith(Protection(true, false))
    val bytes = made.byteContent.getOrElse(fail("no content")).toArray
    val at =
      ByteVector(bytes).indexOfSlice(
        ByteVector("body".getBytes(StandardCharsets.UTF_8))
      )
    bytes(at.toInt) = 'B'
    val changed = made.copy(byteContent = Some(ByteVector(bytes)))
    assert(ring.opening.open(changed, b).isLeft)
    // 送信者をすり替えても、開けません
    assert(ring.opening.open(made.copy(sender = Some(b)), b).isLeft)
  }

  test("DES と Blowfish でも暗号化できる") {
    Seq("DESede" -> 168, "Blowfish" -> 128, "AES" -> 256).foreach(
      (name, size) => {
        val other =
          Cryptography(Algorithms("RSA", 2048, name, size, "SHA256withRSA"))
        val keys = other.keyPair()
        val (wrapped, data) = other.encrypt(keys.getPublic, "text".getBytes)
        val plain = other.decrypt(name, keys.getPrivate, wrapped, data)
        assertEquals(String(plain), "text")
      }
    )
  }

  test("useKeys で決めていない暗号の方式は、受け付けない") {
    val other = Algorithms("RSA", 2048, "AES", 128, "SHA256withRSA")
    val sender =
      Keyring(
        PlatformName("net"),
        other,
        cryptography.publicKey(authority.publicKey),
        TrieMap.empty
      )
    val keys = cryptography.keyPair()
    val certificate =
      authority.certify(LocalName("a"), keys.getPublic.getEncoded)
    sender.add(LocalName("a"), keys, certificate)
    val made =
      sender.sealing
        .seal(
          message,
          Protection(false, true),
          ring.publicKeyOf(LocalName("b")).map(b -> _)
        )
        .fold(sys.error, identity)
    assertEquals(ring.opening.open(made, b), Left("unsupported cipher AES"))
  }
}
