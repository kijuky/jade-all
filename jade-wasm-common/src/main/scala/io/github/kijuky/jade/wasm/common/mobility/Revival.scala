package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.wasm.common.AgentCode
import io.github.kijuky.jade.wasm.common.Guest
import io.github.kijuky.jade.wasm.common.Step
import io.github.kijuky.jade.wasm.common.WasmHost
import scodec.bits.ByteVector

/** 前のプロセスが残したエージェントを、続きから起動します。 */
private[mobility] object Revival {

  /** 続けられないものは、残したままにして、理由をログに出力します。 */
  def effects(host: WasmHost, agentId: LocalName => AgentId): Seq[Effect] =
    host.journal
      .takeLeft()
      .map(_.flatMap(record => {
        val crossing = record.stage.isInstanceOf[Stage.Crossing]
        resident(host, agentId(record.name), record)
          .map(crossing -> _)
          .left
          .map(problem => s"cannot continue ${record.name}: $problem")
      }))
      .map(
        _.fold(
          Effect.Log.apply,
          (crossing, resident) => {
            // 起動し終える前に、同じエージェントを受け入れないように、先にレジストリに載せます
            val away = resident.phase.held.isEmpty
            val name = resident.id.localName
            if (away) host.residents.left(resident.identity, name)
            else host.residents.arrived(resident.identity, name)
            Effect.Spawn(
              name,
              resident,
              taken => {
                // 運ばれる途中で落ちたのなら、同じ名前のエージェントが本人です。ほかは、残しておきます
                if (taken && crossing) resident.close() else resident.release()
                None
              }
            )
          }
        )
      )

  private def resident(
      host: WasmHost,
      id: AgentId,
      record: Record
  ): Either[String, Resident] =
    host
      .bytesOf(record.kind.hash)
      .toRight("no module")
      .map(AgentCode(record.kind.name, record.kind.version, _, record.needs))
      .flatMap(code => new Revival(host, id, code, record).resident)
}

private final class Revival(
    host: WasmHost,
    id: AgentId,
    code: AgentCode,
    record: Record
) {
  def resident: Either[String, Resident] =
    record.stage match {
      case Stage.Staying(data)                     => running(data)
      case Stage.Crossing(data)                    => running(data)
      case Stage.Leaving(data, conversation, dock) =>
        resumed(record.origin, data).map((guest, first) => {
          val trip = Trip(conversation, dock, data)
          Resident.left(
            host,
            id,
            code,
            record,
            Phase.Running(guest),
            trip.notice(id, Reason.Interrupted) +: record.held,
            record.aborted + conversation,
            Entry.Resumed(first, Seq(trip.cancel))
          )
        })
      case gone: Stage.Gone => Right(same(gone.phase, Entry.Done))
      case Stage.Awaited(data, conversation, from, before) =>
        resumed(Some(from), data).map((guest, first) => {
          val arrival = Arrival(conversation, from, guest, data, first)
          same(Phase.Waiting(arrival, before.map(_.phase)), Entry.Done)
        })
    }

  private def same(phase: Phase, entry: Entry): Resident =
    Resident
      .left(host, id, code, record, phase, record.held, record.aborted, entry)

  private def running(data: ByteVector): Either[String, Resident] =
    resumed(record.origin, data).map((guest, first) => {
      same(Phase.Running(guest), Entry.Resumed(first, Nil))
    })

  private def resumed(
      origin: Option[AgentId],
      data: ByteVector
  ): Either[String, (Guest, Step)] =
    for {
      permissions <-
        host.admission.granted(origin, record.kind.hash, record.needs)
      guest <- host.load(code, id, permissions)
      first <-
        guest
          .resume(data)
          .left
          .map(problem => {
            guest.close()
            problem
          })
    } yield (guest, first)
}
