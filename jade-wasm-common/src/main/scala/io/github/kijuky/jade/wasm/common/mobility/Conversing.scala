package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.ConversationId

/** 届いたメッセージの扱いです。 */
private[mobility] trait Conversing {
  self: Resident =>

  /** 移動の会話なら手順を進め、ほかはモジュールに渡します。 */
  def heard(message: AclMessage): Turn =
    if (Handoff.isPartOf(message))
      Handoff
        .read(message)
        .fold(
          Turn(this, Seq(Effect.Log(s"unreadable: ${message.content}")))
        )(
          converse(message, _)
        )
    else accept(message)

  /** モジュールあてのメッセージです。動いていなければ取っておき、移動した後なら転送します。 */
  private def accept(message: AclMessage): Turn =
    phase match {
      case Phase.Running(guest)        => stepped(guest.receive(message))
      case Phase.Gone(there, to, true) =>
        Turn(this, Seq(forward(message, there, to)))
      case _ => Turn(copy(held = held.enqueue(message)), Nil)
    }

  private def converse(message: AclMessage, handoff: Handoff): Turn = {
    val conversation = message.conversationId
    val sender = message.sender.getOrElse(AgentId(""))
    def answer(reply: Handoff): Turn =
      Turn(this, Seq(Effect.Send(reply.to(sender, conversation))))
    (handoff, phase) match {
      case (Handoff.Forwarded(inner), _)
          if visits.get(conversation).contains(AgentName.key(sender.name)) =>
        accept(inner)
      case (Handoff.Transfer, _) if visits.contains(conversation) =>
        answer(Handoff.Transferred)
      case (Handoff.Transfer, Phase.Waiting(arrival, _))
          if arrival.isWith(conversation, sender) =>
        settle(arrival, answer(Handoff.Transferred).effects)
      case (Handoff.Cancelled, Phase.Waiting(arrival, before))
          if arrival.isWith(conversation, sender) =>
        abandon(before)
      case (Handoff.Agreed(needed), Phase.Asking(guest, trip))
          if trip.conversation == conversation =>
        create(guest, trip, needed)
      case (Handoff.Created, Phase.Creating(_, trip))
          if trip.conversation == conversation =>
        depart(trip, sender)
      case (Handoff.Created, Phase.Gone(`conversation`, to, _)) =>
        answer(Handoff.Transfer)
      // 覚えのない会話には答えません。前のプロセスが、本人を移した会話かもしれないからです
      case (Handoff.Created, _) if aborted.contains(conversation) =>
        answer(Handoff.Cancelled)
      case (Handoff.Transferred, Phase.Gone(`conversation`, to, false)) =>
        follow(conversation, to)
      case (Handoff.Returned, gone: Phase.Gone) =>
        host.residents
          .take(conversation)
          .fold(Turn(this, Nil))(welcome(_, gone))
      case _ => refused(handoff, conversation)
    }
  }

  // 拒否されたことや、届かなかったことの通知です。本人を移した後のものは、送り直すので、気にしません
  private def refused(
      handoff: Handoff,
      conversation: ConversationId
  ): Turn = {
    val reason =
      Some(handoff).collect {
        case Handoff.Refused(reason) => reason
        case Handoff.Failed(reason)  => reason
      }
    (reason, phase) match {
      case (Some(why), Phase.Asking(guest, trip))
          if trip.conversation == conversation =>
        stay(guest, trip, why)
      case (Some(why), Phase.Creating(guest, trip))
          if trip.conversation == conversation =>
        stay(guest, trip, why)
      case _ => Turn(this, Nil)
    }
  }
}
