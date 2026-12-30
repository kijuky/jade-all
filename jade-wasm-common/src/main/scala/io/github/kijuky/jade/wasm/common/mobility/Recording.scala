package io.github.kijuky.jade.wasm.common.mobility

/** イベントに対する、[[Resident]] の答えです。`effects` は、`next` を残した後で行います。 */
private[mobility] final case class Turn(next: Resident, effects: Seq[Effect])

/** 頼まれたことを行う前に、次の姿を残します。
  *
  * 残す前に落ちれば、イベントは起きなかったことになります。残した後に落ちれば、続きから始めます。
  */
private[mobility] trait Recording {
  self: Resident =>

  /** `turn` の姿を残します。残せなければ、代わりにすることを返します。 */
  def commit(turn: Turn): Turn =
    if (turn.effects.contains(Effect.Stop))
      entrust(turn, host.journal.remove(identity), None)
    else if (!host.journal.isKept) finish(turn, None)
    else
      turn.next.stage.fold(
        problem => {
          // 状態を書き出せないのは、モジュールの失敗です
          commit(turn.copy(effects = turn.effects ++ Resident.end(problem)))
        },
        stage => record(turn, stage)
      )

  /** `turn` の姿を、`stage` の段階として残します。 */
  def record(turn: Turn, stage: Stage): Turn = {
    val next = turn.next
    val written = next.recordedAt(stage)
    if (!host.journal.isKept) finish(turn, None)
    else if (next.recorded.contains(written)) finish(turn, next.recorded)
    else
      entrust(turn, host.journal.write(written, code.bytes), Some(written))
  }

  /** いまの段階です。動いていれば、モジュールに状態を書き出させます。 */
  def stage: Either[String, Stage] =
    phase match {
      case Phase.Running(guest)    => guest.save().map(Stage.Staying.apply)
      case Phase.Packed(guest)     => guest.save().map(Stage.Crossing.apply)
      case Phase.Asking(_, trip)   => Right(trip.stage)
      case Phase.Creating(_, trip) => Right(trip.stage)
      case gone: Phase.Gone        => Right(Stage.of(gone))
      case Phase.Waiting(arrival, before) =>
        Right(
          Stage.Awaited(
            arrival.data,
            arrival.conversation,
            arrival.from,
            before.map(Stage.of)
          )
        )
    }

  /** `stage` の段階として残す内容です。 */
  def recordedAt(stage: Stage): Record = {
    // 運ばれる途中で落ちたら、続けるモジュールに、移動できなかったことを最初に通知します
    val notice =
      phase match {
        case _: Phase.Packed => Seq(crossingNotice(Reason.Interrupted))
        case _               => Nil
      }
    Record(
      identity,
      id.localName,
      code.kind,
      code.needs,
      origin,
      stage,
      notice ++ held,
      visits,
      aborted,
      alarm
    )
  }

  private def entrust(
      turn: Turn,
      outcome: Journal.Outcome,
      written: Option[Record]
  ): Turn =
    outcome match {
      case Journal.Outcome.Done => finish(turn, written)
      // 残したところから、次のプロセスが続けます。ここでは、もう何もしません
      case Journal.Outcome.Closed => Turn(this, Nil)
      case Journal.Outcome.Failed(problem)
          if hands(turn.next.recorded, written) =>
        // 移動の段階を進めません。相手が送り直すか、時間が過ぎると、また試します
        release(turn.next, this)
        val stuck =
          phase match {
            case Phase.Waiting(_, None) => recorded.isEmpty
            case _                      => false
          }
        Turn(
          this,
          Effect.Log(s"cannot record a move: $problem") +:
            Option.when(stuck)(Effect.Stop).toSeq
        )
      case Journal.Outcome.Failed(problem) =>
        finish(turn, turn.next.recorded).copy(effects =
          Effect.Log(s"cannot record the state: $problem") +: turn.effects
        )
    }

  /** エージェントを動かしてよい側が変わるかどうかです。変わるときは、残せないまま進めると、両方で動くか、両方から消えます。 */
  private def hands(
      before: Option[Record],
      written: Option[Record]
  ): Boolean =
    (before.map(_.stage), written.map(_.stage)) match {
      case (_, Some(_: Stage.Awaited))                      => true
      case (Some(_: Stage.Awaited), Some(_: Stage.Staying)) => true
      case (Some(_: Stage.Awaited | _: Stage.Gone), _)      => false
      case (_, Some(_: Stage.Gone))                         => true
      case _                                                => false
    }

  private def finish(turn: Turn, written: Option[Record]): Turn = {
    release(this, turn.next)
    if (!turn.effects.contains(Effect.Stop))
      turn.next.phase match {
        case _: Phase.Gone => host.residents.left(identity, id.localName)
        case _             => host.residents.arrived(identity, id.localName)
      }
    turn.copy(next = turn.next.copy(recorded = written))
  }

  /** `from` が持っていて、`to` が持っていないインスタンスをクリーンアップします。 */
  private def release(from: Resident, to: Resident): Unit = {
    from.phase.held
      .filterNot(to.phase.held.contains)
      .foreach(_.close())
  }
}
