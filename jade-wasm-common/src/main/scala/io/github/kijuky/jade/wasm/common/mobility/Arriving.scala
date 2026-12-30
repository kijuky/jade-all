package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AgentName

/** やって来る側の手順です。`settle` まで、モジュールは動かしません。 */
private[mobility] trait Arriving {
  self: Resident =>

  def announce(arrival: Arrival): Turn =
    Turn(
      this,
      Seq(
        Effect.Send(Handoff.Created.to(arrival.from, arrival.conversation)),
        Effect.WakeAfter(host.limits.resend)
      )
    )

  /** 動き始めたことを残してから、`before` と、モジュールの頼みを行います。残せなければ、動きません。 */
  def settle(arrival: Arrival, before: Seq[Effect]): Turn = {
    val settled =
      copy(
        phase = Phase.Running(arrival.guest),
        origin = Some(arrival.from),
        visits =
          visits.updated(
            arrival.conversation,
            AgentName.key(arrival.from.name)
          )
      )
    val entered =
      record(Turn(settled, Nil), Stage.Staying(arrival.data))
    entered.next.phase match {
      case _: Phase.Running => entered.next.after(arrival.first, before)
      case _                => entered
    }
  }

  def abandon(before: Option[Phase.Gone]): Turn =
    before.fold(Turn(this, Seq(Effect.Stop)))(gone => {
      val back = copy(phase = gone)
      if (gone.confirmed) back.follow(gone.conversation, gone.to)
      else back.transfer(gone.conversation, gone.to)
    })

  /** 転送エージェントに、本人が戻ってきます。移り終えるまでに届いたメッセージは、取っておきます。 */
  def welcome(arrival: Arrival, gone: Phase.Gone): Turn =
    copy(phase = Phase.Waiting(arrival, Some(gone))).announce(arrival)
}
