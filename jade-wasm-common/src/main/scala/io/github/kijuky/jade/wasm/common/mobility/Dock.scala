package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.wasm.common.AgentCode
import io.github.kijuky.jade.wasm.common.WasmHost
import scodec.bits.ByteVector

import java.time.Duration
import java.time.Instant

/** 受け入れエージェントです。許したエージェントを作り、後の会話は、作ったエージェントに任せます。
  *
  * @param agreements 受け入れると答えて、状態が届くのを待っている会話です
  */
private[wasm] final case class Dock(
    host: WasmHost,
    id: AgentId,
    agentId: LocalName => AgentId,
    agreements: Map[ConversationId, Dock.Agreement]
) extends Automaton {

  /** 前のプロセスが残したエージェントがいれば、続きから起動します。 */
  override def begin: Reaction =
    Reaction(this, Revival.effects(host, agentId))

  override def wake: Reaction = Reaction(this, Nil)

  override def close(): Unit = {}

  override def pack(leaving: Boolean): Either[String, ByteVector] =
    Left("a dock stays in its container")

  override def stranded(reason: Reason): Reaction = Reaction(this, Nil)

  override def departed(): Unit = {}

  override def receive(message: AclMessage): Reaction = {
    val conversation = message.conversationId
    val sender = message.sender.getOrElse(AgentId(""))
    def reply(next: Dock, answer: Handoff): Reaction =
      Reaction(next, Seq(Effect.Send(answer.to(sender, conversation))))
    val handoff =
      Option.when(Handoff.isPartOf(message))(message).flatMap(Handoff.read)
    handoff match {
      case Some(move: Handoff.Move) =>
        Reception(host, sender, move).objection(pending.size).fold({
          val agreement =
            Dock.Agreement(AgentName.key(sender.name), move, host.clock.instant)
          val waiting = pending.updated(conversation, agreement)
          reply(
            copy(agreements = waiting),
            Handoff.Agreed(host.bytesOf(move.kind.hash).isEmpty)
          )
        })(reason => reply(this, Handoff.Refused(reason)))
      case Some(create: Handoff.Create) =>
        val next = copy(agreements = pending.removed(conversation))
        pending
          .get(conversation)
          .filter(_.sender == AgentName.key(sender.name))
          .toRight(Reason.UnknownConversation)
          .flatMap(agreement => {
            next.build(conversation, sender, agreement.move, create)
          })
          .fold(
            reason => reply(next, Handoff.Failed(reason)),
            effect => Reaction(next, Seq(effect))
          )
      case Some(Handoff.Cancelled) =>
        Reaction(copy(agreements = pending.removed(conversation)), Nil)
      // 転送エージェントが、もう終わっていました
      case Some(_: Handoff.Failed) =>
        host.residents.take(conversation).foreach(_.guest.close())
        Reaction(this, Nil)
      case None if message.performative == Performative.Request =>
        reply(this, Handoff.Refused(Reason.Unsupported))
      case _ => Reaction(this, Nil)
    }
  }

  // 状態が届かないまま時間が過ぎた会話は忘れます。移動元は、もう元の場所で続けています
  private def pending: Map[ConversationId, Dock.Agreement] = {
    val limit = Duration.ofMillis(host.limits.answer.toMillis)
    val now = host.clock.instant
    agreements.filter((_, agreement) => agreement.at.plus(limit).isAfter(now))
  }

  private def build(
      conversation: ConversationId,
      sender: AgentId,
      move: Handoff.Move,
      create: Handoff.Create
  ): Either[Reason, Effect] = {
    val known = host.residents.find(move.identity)
    val own = agentId(known.fold(move.name)(_.name))
    Reception(host, sender, move)
      .prepare(own, create.data, create.code)
      .map({ case Prepared(code, guest, first) =>
        val arrival = Arrival(conversation, sender, guest, create.data, first)
        known.fold(spawn(move, code, own, arrival))(_ => {
          // 元の名前の転送エージェントが残っているので、その名前に戻します
          host.residents.offer(arrival)
          Effect.Send(Handoff.Returned.to(own, conversation))
        })
      })
  }

  private def spawn(
      move: Handoff.Move,
      code: AgentCode,
      own: AgentId,
      arrival: Arrival
  ): Effect = {
    // 起動し終える前に、同じエージェントをもう 1 つ作らないように、先にレジストリに載せます
    host.residents.arrived(move.identity, own.localName)
    val resident = Resident.waiting(host, own, code, move.identity, arrival)
    Effect.Spawn(
      own.localName,
      resident,
      _ => {
        resident.close()
        Some(
          Handoff
            .Failed(Reason.AlreadyPresent)
            .to(arrival.from, arrival.conversation)
        )
      }
    )
  }
}

private[wasm] object Dock {

  /** @param sender 移動元の名前の鍵です */
  final case class Agreement(
      sender: String,
      move: Handoff.Move,
      at: Instant
  )
}
