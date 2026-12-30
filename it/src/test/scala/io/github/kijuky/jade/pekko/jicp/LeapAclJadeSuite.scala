package io.github.kijuky.jade.pekko.jicp

import io.github.kijuky.jade.common.jicp.codec.LeapAcl
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.TransportAddress
import jade.lang.acl.LEAPACLCodec
import scodec.bits.BitVector

import java.nio.charset.StandardCharsets

/** LEAP の ACL のエンコードを、オリジナルの JADE と突き合わせます。 */
class LeapAclJadeSuite extends munit.FunSuite {

  test("resolvers とユーザー定義の項目を、JADE と同じ形で読み書きする") {
    val resolver =
      AgentId("resolver@r", Seq(TransportAddress("http://host/acc")))
    val sender =
      AgentId(
        "sender@p",
        Nil,
        Seq(resolver, AgentId("other@r")),
        Map("owner" -> "a b", "role" -> "x")
      )
    val message = AclMessage(Performative.Inform).copy(sender = Some(sender))
    val bytes = LeapAcl.message.encode(message).require.toByteArray

    val jade = LEAPACLCodec().decode(bytes, StandardCharsets.UTF_8.name)
    val back = LEAPACLCodec().encode(jade, StandardCharsets.UTF_8.name)

    assertEquals(jade.getSender.getAllUserDefinedSlot.getProperty("role"), "x")
    assertEquals(
      LeapAcl.message.decodeValue(BitVector(back)).require.sender,
      Some(sender)
    )
  }
}
