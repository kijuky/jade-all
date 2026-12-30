package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.wasm.common.WasmHost
import scodec.bits.ByteVector

import java.util.concurrent.atomic.AtomicBoolean

/** 同じプラットフォームのほかのコンテナーから運ばれてきて、動き始めるのを待っているエージェントです。
  *
  * プラットフォームがロケーションを書き換えてから、動かし始めます。それまでに取りやめになることもあります。
  */
private[jade] final class Landing private (host: WasmHost, resident: Resident) {
  private val settled = AtomicBoolean()

  /** 動かし始めます。[[discard]] の後なら、理由を返します。 */
  def claim(): Either[String, Automaton] =
    Either.cond(settle(), resident, "the move was cancelled")

  /** 移動が取りやめになったので、クリーンアップします。動き始めていれば、何もしません。 */
  def discard(): Unit = {
    if (settle()) resident.close()
  }

  private def settle(): Boolean = {
    host.landings.remove(resident.identity, this)
    settled.compareAndSet(false, true)
  }
}

private[jade] object Landing {

  /** 運ばれてきたエージェントを、動かさずに作ります。
    *
    * @param own このプラットフォームでの ID です
    * @param copy 移動ではなく、クローンかどうかです。クローンは、別のエージェントになります
    */
  def prepare(
      host: WasmHost,
      own: AgentId,
      luggage: ByteVector,
      copy: Boolean
  ): Either[Reason, Landing] =
    Luggage
      .read(luggage)
      .toRight(Reason.Unsupported)
      .flatMap(found => {
        val known =
          if (copy)
            found.copy(
              move = found.move.copy(identity = host.newIdentity()),
              visits = Map.empty,
              aborted = Set.empty
            )
          else found
        // 前の移動が取りやめになって、残っているものです
        host.landings.get(known.move.identity).foreach(_.discard())
        prepare(host, own, known)
      })

  private def prepare(
      host: WasmHost,
      own: AgentId,
      luggage: Luggage
  ): Either[Reason, Landing] = {
    val move = luggage.move
    // クローンの名前は、元のエージェントと違います
    val from =
      own.platformName
        .fold(own)(here => AgentId(s"${move.name}@$here", own.addresses))
    val reception = Reception(host, from, move)
    for {
      _ <- reception.objection(0).toLeft(())
      prepared <- reception.prepare(own, luggage.data, luggage.code)
      resident = Resident.landed(host, own, from, luggage, prepared)
      _ <-
        resident
          .cross(luggage.data)
          .left
          .map(_ => {
            resident.release()
            Reason.Busy
          })
    } yield {
      host.residents.arrived(move.identity, own.localName)
      val landing = new Landing(host, resident)
      host.landings.put(move.identity, landing)
      landing
    }
  }
}
