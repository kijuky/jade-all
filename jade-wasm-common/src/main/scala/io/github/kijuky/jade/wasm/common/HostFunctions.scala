package io.github.kijuky.jade.wasm.common

import io.github.kijuky.jade.common.acl.AclCodec
import io.github.kijuky.jade.common.acl.AgentIdentifier
import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.wasm.common.runtime.HostFunction
import io.github.kijuky.jade.wasm.common.runtime.WasmMemory
import scodec.bits.ByteVector

import java.nio.charset.StandardCharsets
import java.time.Clock
import java.util.concurrent.atomic.AtomicReference

/** モジュールに渡す関数です。頼まれたことは `step` に溜めます。
  *
  * 許していない機能も、呼べる形にはしておき、必ず拒否します。任意の権限が無くても、モジュールを動かせるようにするためです。
  */
private[wasm] object HostFunctions {
  private val Accepted = 0L
  private val Unreadable = 1L
  private val Forbidden = 2L
  private val TooMuch = 3L

  /** 時刻を返さないことを表します。 */
  private val Unknown = -1L

  def apply(
      reach: Reach,
      limits: Limits,
      meters: Meters,
      step: AtomicReference[Step]
  )(using clock: Clock): Seq[HostFunction] = {
    val own =
      ByteVector.view(
        AgentIdentifier.write(reach.id).render.getBytes(StandardCharsets.UTF_8)
      )

    def accept(change: Step => Step): Long = {
      step.set(change(step.get()))
      Accepted
    }

    def send(source: String, bytes: Long): Long =
      AclCodec
        .decode(source)
        .toOption
        .filter(message => {
          (message.receivers ++ message.replyTo).forall(Reach.isReadable)
        })
        .fold(Unreadable)(written => {
          reach
            .message(written)
            .fold(Forbidden)(message => {
              val copies = message.receivers.size.max(1)
              if (meters.sent.take(Quota(copies, copies * bytes)))
                accept(now => now.copy(sent = now.sent :+ message))
              else TooMuch
            })
        })

    Seq(
      function("send", HostFunction.Result.I32)((memory, at, length) => {
        val bytes = Integer.toUnsignedLong(length)
        // 大きすぎるものは、読まずに拒否します
        if (meters.sent.allows(Quota(1, bytes)))
          send(text(memory, at, length), bytes)
        else TooMuch
      }),
      function("move", HostFunction.Result.I32)((memory, at, length) => {
        if (Integer.toUnsignedLong(length) > limits.perCall.bytes) TooMuch
        else
          Expression
            .parse(text(memory, at, length))
            .toOption
            .flatMap(AgentIdentifier.read)
            .filter(Reach.isReadable)
            .fold(Unreadable)(written => {
              reach
                .agent("move", written)
                .fold(Forbidden)(dock => {
                  accept(_.copy(destination = Some(dock)))
                })
            })
      }),
      function("self", HostFunction.Result.I32)((memory, at, capacity) => {
        if (Integer.compareUnsigned(own.length.toInt, capacity) <= 0)
          memory.write(at, own)
        own.length
      }),
      function("state", HostFunction.Result.Nothing)((memory, at, length) => {
        val saved = memory.read(at, length)
        accept(_.copy(saved = Some(saved)))
      }),
      function("log", HostFunction.Result.Nothing)((memory, at, length) => {
        val amount = Quota(1, Integer.toUnsignedLong(length))
        if (!reach.permissions.contains(Permission.log)) Forbidden
        else if (!meters.logged.take(amount)) TooMuch
        else {
          val line = text(memory, at, length)
          accept(now => now.copy(logged = now.logged :+ line))
        }
      }),
      HostFunction(
        Guest.Abi,
        "now",
        0,
        HostFunction.Result.I64,
        (_, _) => {
          if (reach.permissions.contains(Permission.now)) clock.millis
          else Unknown
        }
      ),
      HostFunction(
        Guest.Abi,
        "wake_after",
        1,
        HostFunction.Result.Nothing,
        (_, arguments) => {
          val delay = Integer.toUnsignedLong(arguments.head)
          accept(_.copy(alarm = Some(delay)))
        }
      ),
      HostFunction(
        Guest.Abi,
        "quit",
        0,
        HostFunction.Result.Nothing,
        (_, _) => accept(_.copy(quits = true))
      )
    )
  }

  /** 位置と長さを受け取る関数です。 */
  private def function(name: String, result: HostFunction.Result)(
      run: (WasmMemory, Int, Int) => Long
  ): HostFunction =
    HostFunction(
      Guest.Abi,
      name,
      2,
      result,
      (memory, arguments) => run(memory, arguments.head, arguments.last)
    )

  private def text(memory: WasmMemory, at: Int, length: Int): String =
    String(memory.read(at, length).toArray, StandardCharsets.UTF_8)
}
