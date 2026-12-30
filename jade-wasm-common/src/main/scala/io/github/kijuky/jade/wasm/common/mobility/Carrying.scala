package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.wasm.common.Guest
import scodec.bits.ByteVector

/** 同じプラットフォームのほかのコンテナーに出かける手順です。
  *
  * 会話はせず、JADE の AgentMobility サービスのような、実行環境のしくみに運んでもらいます。名前は変わりません。
  */
private[mobility] trait Carrying {
  self: Resident =>

  /** 移るときは、運ばれる途中であることを、先に残します。 */
  override def pack(leaving: Boolean): Either[String, ByteVector] =
    phase match {
      case Phase.Running(guest) => pack(guest, leaving)
      case Phase.Packed(guest)  => pack(guest, leaving)
      case _                    => Left("in the middle of another move")
    }

  private def pack(guest: Guest, leaving: Boolean): Either[String, ByteVector] =
    guest
      .save()
      .flatMap(data => {
        if (leaving)
          copy(phase = Phase.Packed(guest)).cross(data).map(_ => data)
        else Right(data)
      })
      .map(data => Luggage.write(luggage(data)))

  /** 運ばれる途中であることを残します。 */
  def cross(data: ByteVector): Either[String, Unit] =
    host.journal
      .write(recordedAt(Stage.Crossing(data)), code.bytes) match {
      case Journal.Outcome.Done            => Right(())
      case Journal.Outcome.Failed(problem) =>
        Left(s"cannot record a move: $problem")
      case Journal.Outcome.Closed => Left("the host is closed")
    }

  private def luggage(data: ByteVector): Luggage =
    Luggage(proposal(data.length), visits, aborted, data, Some(code.bytes))

  override def stranded(reason: Reason): Reaction =
    phase match {
      case Phase.Running(guest) => react(strand(guest, reason))
      case Phase.Packed(guest)  => react(strand(guest, reason))
      case _                    => Reaction(this, Nil)
    }

  private def strand(guest: Guest, reason: Reason): Turn =
    copy(phase = Phase.Running(guest), held = crossingNotice(reason) +: held)
      .drain(remind)

  /** 運んでもらえなかったことの通知です。会話はしていないので、会話の ID は空です。 */
  def crossingNotice(reason: Reason): AclMessage =
    Trip.notice(id, ConversationId(""), reason)

  override def departed(): Unit = {
    host.journal.remove(identity)
    host.residents.ended(identity)
    release()
  }
}
