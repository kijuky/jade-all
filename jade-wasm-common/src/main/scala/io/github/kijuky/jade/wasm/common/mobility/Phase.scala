package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.wasm.common.Guest
import io.github.kijuky.jade.wasm.common.Step
import scodec.bits.ByteVector

/** WASM のエージェントの、移動の段階です。モジュールを動かすのは `Running` のときだけです。 */
private[mobility] enum Phase {
  case Running(guest: Guest)

  /** 同じプラットフォームのほかのコンテナーに、運ばれるのを待っています。 */
  case Packed(guest: Guest)

  /** 受け入れてもらえるかを尋ねています。 */
  case Asking(guest: Guest, trip: Trip)

  /** 状態を渡し、作られるのを待っています。ここまでは、やめて `Running` に戻れます。 */
  case Creating(guest: Guest, trip: Trip)

  /** 本人を移しました。もう動きません。`confirmed` になってから、届いたメッセージを転送します。 */
  case Gone(conversation: ConversationId, to: AgentId, confirmed: Boolean)

  /** 移動先に作られ、本人が移ってくるのを待っています。
    *
    * @param before 戻ってきた場合の、それまでの段階です。取り消されると、ここに戻ります
    */
  case Waiting(arrival: Arrival, before: Option[Gone])

  /** 段階が持っているモジュールのインスタンスです。 */
  def held: Option[Guest] =
    this match {
      case Running(guest)      => Some(guest)
      case Packed(guest)       => Some(guest)
      case Asking(guest, _)    => Some(guest)
      case Creating(guest, _)  => Some(guest)
      case Waiting(arrival, _) => Some(arrival.guest)
      case _: Gone             => None
    }
}

/** 出かける移動です。 */
private[mobility] final case class Trip(
    conversation: ConversationId,
    dock: AgentId,
    data: ByteVector
) {
  def stage: Stage = Stage.Leaving(data, conversation, dock)

  /** やめたことを、受け入れエージェントに伝えます。 */
  def cancel: Effect =
    Effect.Send(Handoff.Cancelled.to(dock, conversation))

  /** やめたことを、`agent` のモジュールに伝えるメッセージです。 */
  def notice(agent: AgentId, reason: Reason): AclMessage =
    Trip.notice(agent, conversation, reason)
}

private[mobility] object Trip {

  /** 移動できなかったことを、`agent` のモジュールに伝えるメッセージです。 */
  def notice(
      agent: AgentId,
      conversation: ConversationId,
      reason: Reason
  ): AclMessage =
    Handoff
      .Failed(reason)
      .to(agent, conversation)
      .copy(sender = Some(agent))
}

/** やって来る移動です。
  *
  * @param from 移動元のエージェントです
  * @param data `resume` に渡した状態です
  * @param first `resume` の中で頼まれたことです。本人が移ってくるまで行いません
  */
private[wasm] final case class Arrival(
    conversation: ConversationId,
    from: AgentId,
    guest: Guest,
    data: ByteVector,
    first: Step
) {
  def isWith(other: ConversationId, sender: AgentId): Boolean =
    conversation == other && from.name.equalsIgnoreCase(sender.name)
}

/** エージェントが動き始めるときに、最初にすることです。 */
private[mobility] enum Entry {

  /** 新しく起動します。 */
  case Start(arguments: ByteVector)

  /** 残した状態から続けます。
    *
    * @param first `resume` の中で頼まれたことです
    * @param before それより先に行うことです
    */
  case Resumed(first: Step, before: Seq[Effect])

  /** もう動き始めています。 */
  case Done
}
