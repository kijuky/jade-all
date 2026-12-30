package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.Performative
import scodec.bits.ByteVector
import scodec.codecs

import java.nio.charset.StandardCharsets

/** 同じプラットフォームのほかのコンテナーに運ぶ、エージェントの中身です。
  *
  * jade-on-blood と同じバイト列にします。先頭の語の後に、移動の依頼、これまでの会話、状態、モジュールを、それぞれ長さを付けて並べます。
  *
  * @param aborted このエージェントがやめた移動の会話です。移った後に、まだ返事が届くことがあります
  * @param code モジュールです。移動先が持っていると分かっているときは、省けます
  */
private[mobility] final case class Luggage(
    move: Handoff.Move,
    visits: Map[ConversationId, String],
    aborted: Set[ConversationId],
    data: ByteVector,
    code: Option[ByteVector]
)

private[mobility] object Luggage {
  private val Mark = utf8("jade-wasm-carry-1\n")
  private val layout =
    codecs.list(codecs.variableSizeBytesLong(codecs.uint32, codecs.bytes))

  def write(luggage: Luggage): ByteVector = {
    val history =
      Expression.list(
        "visits",
        Expression.slots(
          Seq(
            ":all" -> VisitsText.write(luggage.visits),
            ":aborted" -> ConversationsText.write(luggage.aborted)
          )
        )
      )
    val parts =
      Seq(
        utf8(HandoffContent.write(luggage.move)),
        utf8(history.render),
        luggage.data,
        luggage.code.getOrElse(ByteVector.empty)
      )
    parts.foldLeft(Mark)((written, part) => {
      written ++ ByteVector.fromInt(part.length.toInt) ++ part
    })
  }

  /** この形でなければ `None` です。 */
  def read(bytes: ByteVector): Option[Luggage] =
    Option
      .when(bytes.startsWith(Mark))(bytes.drop(Mark.length))
      .flatMap(rest => layout.decodeValue(rest.bits).toOption)
      .collect { case List(request, history, data, code) =>
        for {
          move <- moveIn(request)
          slots <-
            history.decodeUtf8.toOption
              .flatMap(Expression.parse(_).toOption)
              .flatMap(Slots.group)
              .map((_, slots) => slots)
          visits <- VisitsText.read(slots.get(":all"))
          // jade-on-blood は書きません
          aborted =
            ConversationsText.read(slots.get(":aborted")).getOrElse(Set.empty)
        } yield Luggage(
          move,
          visits,
          aborted,
          data,
          Option.when(code.nonEmpty)(code)
        )
      }
      .flatten

  private def moveIn(request: ByteVector): Option[Handoff.Move] =
    request.decodeUtf8.toOption
      .map(AclMessage(Performative.Request, Nil, _))
      .flatMap(HandoffContent.read)
      .collect { case move: Handoff.Move => move }

  private def utf8(text: String): ByteVector =
    ByteVector.view(text.getBytes(StandardCharsets.UTF_8))
}
