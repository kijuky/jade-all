package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.wasm.common.Guest

import scala.collection.immutable.Queue

/** 出かける側の手順です。`depart` までは、`stay` で元の場所に戻れます。 */
private[mobility] trait Departing {
  self: Resident =>

  def leave(guest: Guest, dock: AgentId): Turn =
    if (id.platformName.exists(dock.claims))
      Turn(
        copy(phase = Phase.Packed(guest)),
        Seq(Effect.Carry(dock, host.deadline))
      )
    else ask(guest, dock)

  private def ask(guest: Guest, dock: AgentId): Turn =
    guest
      .save()
      .fold(
        failed,
        data => {
          val trip = Trip(host.newConversation(), dock, data)
          val request = proposal(data.length)
          Turn(
            copy(phase = Phase.Asking(guest, trip)),
            Seq(
              Effect.Send(request.to(dock, trip.conversation)),
              Effect.WakeAfter(host.limits.answer)
            )
          )
        }
      )

  /** 移動の依頼です。 */
  def proposal(dataSize: Long): Handoff.Move =
    Handoff.Move(
      id.localName,
      identity,
      code.kind,
      code.needs,
      Guest.Abi,
      code.bytes.length,
      dataSize
    )

  def create(guest: Guest, trip: Trip, needed: Boolean): Turn = {
    val create = Handoff.Create(trip.data, Option.when(needed)(code.bytes))
    Turn(
      copy(phase = Phase.Creating(guest, trip)),
      Seq(
        Effect.Send(create.to(trip.dock, trip.conversation)),
        Effect.WakeAfter(host.limits.answer)
      )
    )
  }

  /** ここを過ぎると、もう動きません。残せなかったときは、過ぎません。 */
  def depart(trip: Trip, to: AgentId): Turn =
    copy(phase = Phase.Gone(trip.conversation, to, false), alarm = None)
      .transfer(trip.conversation, to)

  def transfer(there: ConversationId, to: AgentId): Turn =
    Turn(
      this,
      Seq(
        Effect.Send(Handoff.Transfer.to(to, there)),
        Effect.WakeAfter(host.limits.resend)
      )
    )

  def follow(there: ConversationId, to: AgentId): Turn =
    Turn(
      copy(phase = Phase.Gone(there, to, true), held = Queue.empty),
      held.map(forward(_, there, to)) :+
        Effect.WakeAfter(host.limits.forwarding)
    )

  def forward(
      message: AclMessage,
      there: ConversationId,
      to: AgentId
  ): Effect =
    Effect.Send(Handoff.Forwarded(message).to(to, there))

  /** 移動をやめて、ここで続けます。モジュールには、最初に理由を通知します。 */
  def stay(guest: Guest, trip: Trip, reason: Reason): Turn =
    // 移動している間は、返事を待つのに使っていたので、モジュールのタイマーを掛け直します
    copy(
      phase = Phase.Running(guest),
      held = trip.notice(id, reason) +: held,
      aborted = aborted + trip.conversation
    ).drain(trip.cancel +: remind)
}
