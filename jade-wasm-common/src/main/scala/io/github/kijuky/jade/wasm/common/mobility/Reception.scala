package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.wasm.common.AgentCode
import io.github.kijuky.jade.wasm.common.Guest
import io.github.kijuky.jade.wasm.common.Permission
import io.github.kijuky.jade.wasm.common.Step
import io.github.kijuky.jade.wasm.common.WasmHost
import scodec.bits.ByteVector

/** 移動してくるエージェントを受け入れてよいかを確かめ、動かす用意をします。
  *
  * @param from 移動元のエージェントです
  */
private[mobility] final class Reception(
    host: WasmHost,
    from: AgentId,
    move: Handoff.Move
) {
  private val limits = host.limits
  private val known = host.residents.find(move.identity)

  /** 受け入れない理由です。
    *
    * @param expected 受け入れると答えて、まだ来ていないエージェントの数です
    */
  def objection(expected: Int): Option[Reason] = {
    val total = host.residents.count + expected
    val refused =
      Seq(
        Reason.Unsupported -> (move.abi != Guest.Abi),
        Reason.TooLarge ->
          (move.codeSize > limits.codeSize || move.dataSize > limits.dataSize),
        Reason.AlreadyPresent -> known.exists(!_.away),
        Reason.Busy -> (total >= limits.residents)
      ).collectFirst { case (reason, true) => reason }
    granted.left.toOption.orElse(refused)
  }

  private def granted: Either[Reason, Seq[Permission]] =
    host.admission.granted(Some(from), move.kind.hash, move.needs)

  /** モジュールをロードし、状態を渡します。モジュールが頼んだことは、まだ行いません。
    *
    * @param sent 送られてきたモジュールです。無ければ、前から持っているものを使います
    */
  def prepare(
      own: AgentId,
      data: ByteVector,
      sent: Option[ByteVector]
  ): Either[Reason, Prepared] =
    for {
      _ <- Either.cond(!known.exists(!_.away), (), Reason.AlreadyPresent)
      code <- received(sent)
      _ <- Either.cond(data.length <= limits.dataSize, (), Reason.TooLarge)
      permissions <- granted
      guest <-
        host
          .load(code, own, permissions)
          .left
          .map(_ => Reason.BadCode)
      first <-
        guest
          .resume(data)
          .left
          .map(_ => {
            guest.close()
            Reason.BadData
          })
    } yield {
      host.keep(code)
      Prepared(code, guest, first)
    }

  private def received(sent: Option[ByteVector]): Either[Reason, AgentCode] =
    sent
      .orElse(host.bytesOf(move.kind.hash))
      .map(AgentCode(move.kind.name, move.kind.version, _, move.needs))
      .filter(code => {
        code.kind.hash == move.kind.hash &&
        code.bytes.length <= limits.codeSize
      })
      .toRight(Reason.BadCode)
}

/** 動かす用意のできたエージェントです。
  *
  * @param first `resume` の中で頼まれたことです
  */
private[mobility] final case class Prepared(
    code: AgentCode,
    guest: Guest,
    first: Step
)
