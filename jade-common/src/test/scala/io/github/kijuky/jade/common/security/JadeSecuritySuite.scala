package io.github.kijuky.jade.common.security

import io.github.kijuky.jade.common.acl.AclCodec
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.crypto.Algorithms
import io.github.kijuky.jade.common.security.crypto.Cryptography
import io.github.kijuky.jade.common.security.crypto.KeyAuthority
import io.github.kijuky.jade.common.security.crypto.Keyring
import io.github.kijuky.jade.common.security.crypto.Protection
import io.github.kijuky.jade.common.security.crypto.Sealed
import io.github.kijuky.jade.common.security.serialization.SecurityObjects

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import java.util.Base64
import scala.collection.concurrent.TrieMap

/** JADE-S が実際に署名して送った 1 通を読みます。鍵は、この記録を採るときに使い捨てで作ったものです。 */
class JadeSecuritySuite extends munit.FunSuite {
  private def bytes(lines: Seq[String]): Array[Byte] =
    Base64.getDecoder.decode(lines.mkString)

  // エンベロープの X-security の値です
  private val security =
    bytes(
      Seq(
        "rO0ABXVyADFbTGphZGUuZG9tYWluLkZJUEFBZ2VudE1hbmFnZW1lbnQuU2VjdXJp",
        "dHlPYmplY3Q7WnqVfP1/sDsCAAB4cAAAAAFzcgAuamFkZS5kb21haW4uRklQQUFn",
        "ZW50TWFuYWdlbWVudC5TZWN1cml0eU9iamVjdLIMF18gSFa8AgAESQAEdHlwZUwA",
        "BmNvbnZJZHQAEkxqYXZhL2xhbmcvU3RyaW5nO0wAB2VuY29kZWR0ABJMamF2YS9s",
        "YW5nL09iamVjdDtMAAZmb3JtYXRxAH4AA3hwAAAAAXQAA2MtMXVyAAJbQqzzF/gG",
        "CFTgAgAAeHAAAAKZrO0ABXNyAB9qYWRlLnNlY3VyaXR5LnV0aWwuU2VjdXJpdHlE",
        "YXRh1sd20aE46y0CAARJAARzaXplTAAJYWxnb3JpdGhtdAASTGphdmEvbGFuZy9T",
        "dHJpbmc7WwAEZGF0YXQAAltCTAADa2V5dAAdTGphZGUvc2VjdXJpdHkvSkFERVBy",
        "aW5jaXBhbDt4cAAAAAB0AAtTSEExd2l0aFJTQXVyAAJbQqzzF/gGCFTgAgAAeHAA",
        "AABAc3njwJ/ANSwF0zhpEu9/oUdsbmrp2pob9R/AN+Wnsi82yfjjyKVyCDhtCAOh",
        "OHO8MgrHXHC2Nk/WtBuODCFfI3NyACRqYWRlLnNlY3VyaXR5LmltcGwuSkFERVBy",
        "aW5jaXBhbEltcGynpOfcgpQSmwIAAkwABG5hbWVxAH4AAUwACHNkc2lOYW1ldAAY",
        "TGphZGUvc2VjdXJpdHkvU0RTSU5hbWU7eHB0ABtzZW5kZXJAMTI3LjAuMC4xOjI1",
        "MDk5L0pBREVzcgAfamFkZS5zZWN1cml0eS5pbXBsLlNEU0lOYW1lSW1wbBFHZ0GO",
        "8D58AgAETAAJYWxnb3JpdGhtcQB+AAFbAAdlbmNvZGVkcQB+AAJMAAZmb3JtYXRx",
        "AH4AAVsABG5hbWV0ABNbTGphdmEvbGFuZy9TdHJpbmc7eHB0AANSU0F1cQB+AAYA",
        "AABeMFwwDQYJKoZIhvcNAQEBBQADSwAwSAJBAK6HPxm3t/9hrlbuOLDcAPQSLsjZ",
        "2Um7/G9L7+PdYf++B2PBIdNIFHPxBk6cj6PGOrxvUilYv//fgw43UwpE2UkCAwEA",
        "AXQABVguNTA5dXIAE1tMamF2YS5sYW5nLlN0cmluZzut0lbn6R17RwIAAHhwAAAA",
        "AXQAAS50AARKQURF"
      )
    )

  private val payload =
    bytes(
      Seq(
        "KElORk9STQogOnNlbmRlciAgKCBhZ2VudC1pZGVudGlmaWVyIDpuYW1lIHNlbmRl",
        "ckAxMjcuMC4wLjE6MjUwOTkvSkFERSAgOmFkZHJlc3NlcyAoc2VxdWVuY2UgaHR0",
        "cDovLzEyNy4wLjAuMToyNTA5Ny9hY2MgKSkKIDpyZWNlaXZlciAgKHNldCAoIGFn",
        "ZW50LWlkZW50aWZpZXIgOm5hbWUgcGVlckBvdGhlciAgOmFkZHJlc3NlcyAoc2Vx",
        "dWVuY2UgaHR0cDovLzEyNy4wLjAuMToyNTA5OC9hY2MgKSkgKQogOmNvbnRlbnQg",
        "ICJzaWduZWQgYnkgSkFERS1TIiAKIDpjb252ZXJzYXRpb24taWQgIGMtMSAp"
      )
    )

  private val from = AgentId("sender@127.0.0.1:25099/JADE")
  private val receiver = AgentId("peer@other")

  private def ring: Keyring = {
    val authority = KeyAuthority(Algorithms.jadeS)
    Keyring(
      PlatformName("other"),
      Algorithms.jadeS,
      Cryptography(Algorithms.jadeS).publicKey(authority.publicKey),
      TrieMap.empty
    )
  }

  private def received(payload: Array[Byte]) =
    Sealed(
      payload,
      security,
      Array.emptyByteArray,
      AclCodec.representation,
      StandardCharsets.US_ASCII
    ).message(Some(from), Seq(receiver))

  test("JADE-S の署名を確かめて、本文を読む") {
    val keys = ring
    val first =
      keys.opening.open(received(payload), receiver).fold(sys.error, identity)
    assertEquals(first.content, "signed by JADE-S")
    assertEquals(Protection.signed(first), true)
    // 鍵を登録するまでは、所有者を確かめられません
    assertEquals(Protection.signer(first), None)
    keys.trust(from, Protection.signerKey(first).getOrElse(fail("not signed")))
    val second = keys.opening.open(received(payload), receiver)
    assertEquals(second.map(Protection.signer), Right(Some(from.name)))
  }

  test("JADE-S の署名した本文を書き換えると、開けない") {
    val changed =
      String(payload, StandardCharsets.US_ASCII).replace(
        "signed by",
        "forged by"
      )
    assert(ring.opening.open(received(changed.getBytes), receiver).isLeft)
  }

  test("違う鍵を登録した送信者のものは、開けない") {
    val keys = ring
    val other = Cryptography(Algorithms.jadeS).keyPair().getPublic
    keys.trust(from, other)
    assert(keys.opening.open(received(payload), receiver).isLeft)
  }

  // この形は、オリジナルの JADE-S のコンテナーが読めることを手元で確かめたものです
  test("所有者の証明の形を変えない") {
    val digest =
      MessageDigest
        .getInstance("SHA-256")
        .digest(SecurityObjects.ownership("a@p", UserName("bob")))
    assertEquals(
      digest.map("%02x".format(_)).mkString,
      "6f6f8936a138ce32a51990b69afe10904b3affc210508759cafeeda71b07793d"
    )
  }
}
