package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.wasm.common.AgentCode
import io.github.kijuky.jade.wasm.common.Guest
import io.github.kijuky.jade.wasm.common.Step
import io.github.kijuky.jade.wasm.common.WasmHost
import scodec.bits.ByteVector

import java.time.Instant
import scala.annotation.tailrec
import scala.collection.immutable.Queue

/** WASM のエージェントです。移動した後は、元の名前に届いたメッセージの転送エージェントになります。
  *
  * 移動の決まりは、wiki の「WASM エージェントの移動プロトコル」の「移動の会話」のとおりです。
  *
  * @param held モジュールにまだ渡していないメッセージです
  * @param origin 最後に移ってきたときの、移動元です。このホストで起動したものなら `None` です
  * @param visits 移ってきた会話と、そのときの移動元の名前です
  * @param alarm モジュールのタイマーの時刻です。移動先には運びません
  * @param aborted 自分がやめた移動の会話です
  * @param recorded 最後に残した内容です
  */
private[wasm] final case class Resident private[mobility] (
    host: WasmHost,
    id: AgentId,
    code: AgentCode,
    identity: Identity,
    origin: Option[AgentId],
    phase: Phase,
    held: Queue[AclMessage],
    visits: Map[ConversationId, String],
    aborted: Set[ConversationId],
    alarm: Option[Instant],
    entry: Entry,
    recorded: Option[Record]
) extends Automaton
    with Departing
    with Timing
    with Arriving
    with Conversing
    with Carrying
    with Recording {
  override def begin: Reaction =
    react({
      val begun = copy(entry = Entry.Done)
      (phase, entry) match {
        case (Phase.Running(guest), Entry.Start(arguments)) =>
          begun.stepped(guest.start(arguments))
        case (_: Phase.Running, Entry.Resumed(first, before)) =>
          begun.after(first, before ++ remind)
        case (Phase.Gone(there, to, true), _) => begun.follow(there, to)
        case _                                => begun.woken
      }
    })

  override def wake: Reaction = react(woken)

  override def receive(message: AclMessage): Reaction =
    react(heard(message))

  /** 次の姿を残してから、頼むことを返します。[[WasmHost.close]] の後は、何も起きません。 */
  private[mobility] def react(turn: => Turn): Reaction = {
    val done = if (host.journal.isClosed) Turn(this, Nil) else commit(turn)
    Reaction(done.next, done.effects)
  }

  private def woken: Turn =
    phase match {
      case Phase.Asking(guest, trip)    => stay(guest, trip, Reason.Timeout)
      case Phase.Creating(guest, trip)  => stay(guest, trip, Reason.Timeout)
      case Phase.Waiting(arrival, _)    => announce(arrival)
      case Phase.Gone(there, to, false) => transfer(there, to)
      case Phase.Gone(_, _, true)       => Turn(this, Seq(Effect.Stop))
      case Phase.Running(guest)         => ring(guest)
      case _: Phase.Packed              => Turn(this, Nil)
    }

  // 移動の途中なら、どちらが本人かが決まっていないので、残したものは消しません
  override def close(): Unit = {
    host.residents.ended(identity)
    phase match {
      case _: Phase.Running | _: Phase.Packed | Phase.Gone(_, _, true) =>
        host.journal.remove(identity)
      case _ => ()
    }
    release()
  }

  /** インスタンスだけをクリーンアップします。残したものは消しません。 */
  def release(): Unit = {
    phase.held.foreach(_.close())
  }

  // モジュールを動かした結果

  private[mobility] def stepped(result: Either[String, Step]): Turn =
    result.fold(failed, step => after(step, Nil))

  private[mobility] def failed(problem: String): Turn =
    Turn(this, Resident.end(problem))

  /** 呼び出しの中で頼まれたことを行い、溜まっているメッセージを順に渡します。 */
  @tailrec
  private[mobility] def after(step: Step, before: Seq[Effect]): Turn = {
    val now = arranged(step)
    val effects =
      before ++ step.logged.map(Effect.Log.apply) ++
        step.sent.map(Effect.Send.apply) ++
        step.alarm.toSeq.flatMap(_ => now.remind)
    (phase, step.destination) match {
      case _ if step.quits => Turn(now, effects :+ Effect.Stop)
      case (Phase.Running(guest), Some(dock)) =>
        val left = now.leave(guest, dock)
        left.copy(effects = effects ++ left.effects)
      case (Phase.Running(guest), None) if held.nonEmpty =>
        val (message, rest) = held.dequeue
        guest.receive(message) match {
          case Right(next)   => now.copy(held = rest).after(next, effects)
          case Left(problem) =>
            Turn(now, effects ++ Resident.end(problem))
        }
      case _ => Turn(now, effects)
    }
  }

  private[mobility] def drain(before: Seq[Effect]): Turn =
    after(Step.empty, before)
}

private[wasm] object Resident {

  /** 続けられなくなったエージェントを、終わらせます。 */
  private[mobility] def end(problem: String): Seq[Effect] =
    Seq(Effect.Log(problem), Effect.Stop)

  def fresh(
      host: WasmHost,
      id: AgentId,
      code: AgentCode,
      guest: Guest,
      arguments: ByteVector
  ): Resident =
    new Resident(
      host,
      id,
      code,
      host.newIdentity(),
      None,
      Phase.Running(guest),
      Queue.empty,
      Map.empty,
      Set.empty,
      None,
      Entry.Start(arguments),
      None
    )

  /** 移ってくるのを待つエージェントです。 */
  def waiting(
      host: WasmHost,
      id: AgentId,
      code: AgentCode,
      identity: Identity,
      arrival: Arrival
  ): Resident =
    new Resident(
      host,
      id,
      code,
      identity,
      None,
      Phase.Waiting(arrival, None),
      Queue.empty,
      Map.empty,
      Set.empty,
      None,
      Entry.Done,
      None
    )

  /** 同じプラットフォームのほかのコンテナーから、`from` の名前で運ばれてきたエージェントです。 */
  def landed(
      host: WasmHost,
      id: AgentId,
      from: AgentId,
      luggage: Luggage,
      prepared: Prepared
  ): Resident =
    new Resident(
      host,
      id,
      prepared.code,
      luggage.move.identity,
      Some(from),
      Phase.Running(prepared.guest),
      Queue.empty,
      luggage.visits,
      luggage.aborted,
      None,
      Entry.Resumed(prepared.first, Nil),
      None
    )

  /** 前のプロセスが残した `record` の続きです。 */
  def left(
      host: WasmHost,
      id: AgentId,
      code: AgentCode,
      record: Record,
      phase: Phase,
      held: Seq[AclMessage],
      aborted: Set[ConversationId],
      entry: Entry
  ): Resident =
    new Resident(
      host,
      id,
      code,
      record.identity,
      record.origin,
      phase,
      held.to(Queue),
      record.visits,
      aborted,
      record.alarm,
      entry,
      Some(record)
    )
}
