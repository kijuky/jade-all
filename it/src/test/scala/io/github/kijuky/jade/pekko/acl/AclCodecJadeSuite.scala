package io.github.kijuky.jade.pekko.acl

import io.github.kijuky.jade.common.acl.AclCodec
import io.github.kijuky.jade.common.acl.AclSamples
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.Performative
import jade.core.AID
import jade.lang.acl.ACLMessage
import jade.lang.acl.StringACLCodec
import scodec.bits.ByteVector

import java.io.StringReader
import java.io.StringWriter

/** ACL の文字列の読み書きを、オリジナルの JADE の読み書きと突き合わせます。 */
class AclCodecJadeSuite extends munit.FunSuite {
  private def jadeDecode(source: String): ACLMessage =
    StringACLCodec(StringReader(source), StringWriter()).decode()

  test("書いたものを JADE が読める") {
    val message = jadeDecode(AclCodec.encode(AclSamples.full))

    assertEquals(message.getPerformative, ACLMessage.REQUEST)
    assertEquals(message.getSender.getName, "alice@a")
    assertEquals(message.getContent, AclSamples.full.content)
    assertEquals(message.getOntology, "an ontology")
    assertEquals(message.getReplyWith, "123")
    assertEquals(
      message.getReplyByDate.toInstant,
      AclSamples.full.replyBy.getOrElse(fail("no reply-by"))
    )
    assertEquals(message.getUserDefinedParameter("trace"), "x y")
  }

  test("resolvers とユーザー定義の項目を、JADE との間で読み書きする") {
    val message = AclMessage(Performative.Inform, Seq(AclSamples.detailed), "x")

    val read = jadeDecode(AclCodec.encode(message))
    val receiver = read.getAllReceiver.next().asInstanceOf[AID]

    assertEquals(receiver.getAllUserDefinedSlot.getProperty("Owner"), "a b")
    val resolver = receiver.getAllResolvers.next().asInstanceOf[AID]
    assertEquals(resolver.getName, "resolver@r")
    assertEquals(
      AclCodec.decode(read.toString).map(_.receivers),
      Right(Seq(AclSamples.detailed))
    )
  }

  test("JADE が書いたものを読める") {
    val message = ACLMessage(ACLMessage.INFORM)
    message.setSender(AID("carol@c", AID.ISGUID))
    message.addReceiver(AID("dave@d", AID.ISGUID))
    message.setContent("a \"quoted\" word")
    message.setConversationId("42")

    val decoded = AclCodec.decode(message.toString)

    assertEquals(
      decoded,
      Right(
        AclMessage(
          Performative.Inform,
          Seq(AgentId("dave@d")),
          "a \"quoted\" word"
        ).copy(
          sender = Some(AgentId("carol@c")),
          conversationId = ConversationId("42")
        )
      )
    )
  }

  test("すべてのパフォーマティブを JADE が読める") {
    Performative.values.foreach(performative => {
      val encoded = AclCodec.encode(AclMessage(performative))
      val jade = jadeDecode(encoded).getPerformative
      assertEquals(
        ACLMessage.getPerformative(jade).toLowerCase,
        performative.wireName
      )
    })
  }

  test("バイト列の内容を、JADE と同じ形で読み書きする") {
    val data = Array.tabulate[Byte](256)(_.toByte)
    val message =
      AclMessage(Performative.Inform).copy(byteContent = Some(ByteVector(data)))

    val byJade = jadeDecode(AclCodec.encode(message))
    val writer = StringWriter()
    StringACLCodec(StringReader(""), writer).write(byJade)

    assert(byJade.getByteSequenceContent.sameElements(data))
    assertEquals(
      AclCodec.decode(writer.toString).map(_.byteContent),
      Right(message.byteContent)
    )
  }
}
