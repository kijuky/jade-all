package io.github.kijuky.jade.pekko.jicp

import io.github.kijuky.jade.common.jicp.codec.ValueCodecs
import io.github.kijuky.jade.common.jicp.protocol.Dispatch
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.security.crypto.Sealed
import jade.core.AID
import jade.core.GenericCommand
import jade.core.messaging.GenericMessage
import jade.core.messaging.MessagingSlice
import jade.core.messaging.MultipleGenericMessage
import jade.domain.FIPAAgentManagement.Envelope
import jade.domain.FIPAAgentManagement.Property
import jade.imtp.leap.LeapCommands
import jade.lang.acl.ACLMessage
import scodec.bits.BitVector

import java.nio.charset.StandardCharsets
import scala.jdk.CollectionConverters.*

/** JADE が、溜まった送信をまとめて送る形を、JADE が書いたバイト列で確かめます。 */
class MultipleMessagesSuite extends munit.FunSuite {
  private val receiver = AID("receiver@p", AID.ISGUID)

  private def plain(content: String): GenericMessage = {
    val message = ACLMessage(ACLMessage.INFORM)
    message.setSender(AID("sender@p", AID.ISGUID))
    message.addReceiver(receiver)
    message.setContent(content)
    GenericMessage(message)
  }

  // JADE-S と同じく、本文は暗号化して、鍵などをエンベロープの項目に入れます
  private def protectedMessage(payload: String): GenericMessage = {
    val envelope = Envelope()
    envelope.setFrom(AID("sender@p", AID.ISGUID))
    envelope.addTo(receiver)
    envelope.setAclRepresentation("fipa.acl.rep.string.std")
    envelope.setPayloadEncoding(StandardCharsets.UTF_8.name)
    // JADE-S の値は、Java のシリアライズ形式で届きます
    envelope.addProperties(Property(Sealed.SecurityProperty, Array(1)))
    val message =
      GenericMessage(envelope, payload.getBytes(StandardCharsets.UTF_8))
    message.setSender(AID("sender@p", AID.ISGUID))
    message
  }

  // JADE が書いた配送のコマンドを読みます
  private def dispatched(messages: GenericMessage*): Seq[AclMessage] = {
    val multiple = MultipleGenericMessage(0)
    multiple.setMessages(messages.asJava)
    val command =
      GenericCommand(
        MessagingSlice.H_DISPATCHLOCALLY,
        MessagingSlice.NAME,
        Option.empty[String].orNull
      )
    command.addParam(Option.empty[AID].orNull)
    command.addParam(multiple)
    command.addParam(receiver)
    val bytes = LeapCommands.accept(1, command)
    ValueCodecs.command
      .decodeValue(BitVector(bytes))
      .require
      .params
      .headOption match {
      case Some(Value.Horizontal(Dispatch(found, to))) =>
        assertEquals(to, AgentId("receiver@p"))
        found
      case other => fail(s"not a dispatch: $other")
    }
  }

  test("まとめて届いたメッセージを、1 通ずつ順に読む") {
    val found = dispatched(plain("1"), plain("2"), plain("3"), plain("4"))

    assertEquals(found.map(_.content), Seq("1", "2", "3", "4"))
    assertEquals(found.flatMap(_.sender).distinct, Seq(AgentId("sender@p")))
  }

  test("保護されたメッセージが混ざっていても、それぞれの保護を残して読む") {
    val found =
      dispatched(
        plain("1"),
        protectedMessage("sealed"),
        plain("3")
      )

    assertEquals(
      found.map(message => {
        Sealed.of(message).fold(message.content)(part => {
          String(part.payload, StandardCharsets.UTF_8)
        })
      }),
      Seq("1", "sealed", "3")
    )
  }
}
