package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.acl.AclCodec
import io.github.kijuky.jade.common.acl.AgentIdentifier
import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.wasm.common.AgentKind
import scodec.bits.ByteVector

import java.nio.charset.StandardCharsets
import java.time.Instant
import scala.util.Try

/** [[Record]] を、移動の会話と同じ S 式で書きます。 */
private[mobility] object RecordText {

  /** 書き方のバージョンです。違うものは読みません。 */
  private val Version = "1"

  def write(record: Record): ByteVector = {
    val origin = record.origin.map(":origin" -> AgentIdentifier.write(_))
    val alarm =
      record.alarm.map(at => ":alarm" -> Expression.Quoted(at.toString))
    val slots =
      Slots.write(
        ":version" -> Version,
        ":identity" -> record.identity,
        ":name" -> record.name,
        ":kind" -> record.kind.toString
      ) ++ Expression.slots(
        Seq(
          ":needs" -> NeedsText.write(record.needs),
          ":stage" -> written(record.stage),
          ":held" -> Items.write(record.held.map(message => {
            Expression.Quoted(encoded(message))
          })),
          ":visits" -> VisitsText.write(record.visits),
          ":aborted" -> ConversationsText.write(record.aborted)
        ) ++ origin ++ alarm
      )
    val text = Expression.list("agent", slots).render
    ByteVector.view(text.getBytes(StandardCharsets.UTF_8))
  }

  /** 1 つでも読めない項目があれば `None` です。 */
  def read(written: ByteVector): Option[Record] =
    for {
      text <- written.decodeUtf8.toOption
      values <-
        Expression.parse(text).toOption.flatMap(Slots.group).collect {
          case ("agent", slots) => slots
        }
      _ <- values.text(":version").filter(_ == Version)
      identity <- values.text(":identity")
      name <- values.text(":name")
      kind <- values.text(":kind").flatMap(AgentKind.parse)
      needs <- NeedsText.read(values.get(":needs"))
      stage <- values.get(":stage").flatMap(Slots.group).flatMap(readStage)
      held <- Items.read(values.get(":held"))(item => decoded(item.text))
      visits <- VisitsText.read(values.get(":visits"))
      aborted <- ConversationsText.read(values.get(":aborted"))
      origin <- optional(values.get(":origin"))(AgentIdentifier.read)
      alarm <-
        optional(values.get(":alarm"))(item => {
          Try(Instant.parse(item.text)).toOption
        })
    } yield Record(
      Identity(identity),
      LocalName(name),
      kind,
      needs,
      origin,
      stage,
      held,
      visits,
      aborted,
      alarm
    )

  private def written(stage: Stage): Expression =
    stage match {
      case Stage.Staying(data) =>
        Expression.list("staying", Slots.write(":data" -> data.toBase64))
      case Stage.Crossing(data) =>
        Expression.list("crossing", Slots.write(":data" -> data.toBase64))
      case Stage.Leaving(data, conversation, dock) =>
        moving("leaving", conversation, dock)(":data" -> data.toBase64)
      case Stage.Gone(conversation, to, confirmed) =>
        moving("gone", conversation, to)(":confirmed" -> confirmed.toString)
      case Stage.Awaited(data, conversation, from, before) =>
        val waiting =
          moving("awaited", conversation, from)(":data" -> data.toBase64)
        before.fold(waiting)(gone => {
          Expression.Group(
            waiting.items ++ Expression.slots(Seq(":before" -> written(gone)))
          )
        })
    }

  private def moving(
      head: String,
      conversation: ConversationId,
      peer: AgentId
  )(more: (String, String)): Expression.Group =
    Expression.Group(
      Expression.Atom(head) +:
        (Slots.write(":conversation" -> conversation, more) ++
          Expression.slots(Seq(":peer" -> AgentIdentifier.write(peer))))
    )

  private def readStage(head: String, values: Slots): Option[Stage] = {
    val data = values.bytes(":data")
    val conversation =
      values.text(":conversation").map(ConversationId.apply)
    val peer = values.get(":peer").flatMap(AgentIdentifier.read)
    head match {
      case "staying"  => data.map(Stage.Staying.apply)
      case "crossing" => data.map(Stage.Crossing.apply)
      case "leaving"  =>
        data.zip(conversation).zip(peer).map { case ((state, there), dock) =>
          Stage.Leaving(state, there, dock)
        }
      case "gone"    => gone(values)
      case "awaited" =>
        for {
          state <- data
          there <- conversation
          from <- peer
          before <-
            optional(values.get(":before"))(written => {
              Slots.group(written).flatMap((_, slots) => gone(slots))
            })
        } yield Stage.Awaited(state, there, from, before)
      case _ => None
    }
  }

  private def gone(values: Slots): Option[Stage.Gone] =
    for {
      conversation <- values.text(":conversation").map(ConversationId.apply)
      to <- values.get(":peer").flatMap(AgentIdentifier.read)
      confirmed <- values.text(":confirmed").flatMap(_.toBooleanOption)
    } yield Stage.Gone(conversation, to, confirmed)

  /** 書かれていなければ `Some(None)`、書かれているのに読めなければ `None` です。 */
  private def optional[A](written: Option[Expression])(
      read: Expression => Option[A]
  ): Option[Option[A]] =
    written.fold[Option[Option[A]]](Some(None))(read(_).map(Some.apply))

  private def encoded(message: AclMessage): String =
    ByteVector
      .view(AclCodec.encode(message).getBytes(StandardCharsets.UTF_8))
      .toBase64

  private def decoded(base64: String): Option[AclMessage] =
    ByteVector
      .fromBase64(base64)
      .flatMap(_.decodeUtf8.toOption)
      .flatMap(AclCodec.decode(_).toOption)
}
