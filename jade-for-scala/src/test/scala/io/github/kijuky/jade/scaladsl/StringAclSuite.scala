package io.github.kijuky.jade.scaladsl

import jade.core.AID
import jade.lang.acl.ACLMessage
import jade.lang.acl.StringACLCodec

import java.nio.charset.StandardCharsets

/** ACL の文字列表現での、ASCII でない文字を含む名前です。 */
class StringAclSuite extends munit.FunSuite {
  private val name = "受付@jade"

  private def decode(source: String): ACLMessage =
    StringACLCodec().decode(
      source.getBytes(StandardCharsets.UTF_8),
      StandardCharsets.UTF_8.name
    )

  test("引用符で囲まれていない名前を読む") {
    val message =
      decode(
        s"""(INFORM :sender ( agent-identifier :name $name ) :protocol 挨拶 )"""
      )

    assertEquals(message.getSender.getName, name)
    assertEquals(message.getProtocol, "挨拶")
  }

  test("前のバージョンの JADE が読めるように、名前を引用符で囲んで書く") {
    val message = ACLMessage(ACLMessage.INFORM)
    message.setSender(AID(name, AID.ISGUID))

    val written = message.toString

    assert(written.contains(s""":name "$name""""), written)
    assertEquals(decode(written).getSender.getName, name)
  }
}
