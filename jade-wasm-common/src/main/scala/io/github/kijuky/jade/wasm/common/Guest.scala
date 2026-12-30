package io.github.kijuky.jade.wasm.common

import io.github.kijuky.jade.common.acl.AclCodec
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.wasm.common.runtime.Bounded
import io.github.kijuky.jade.wasm.common.runtime.WasmInstance
import io.github.kijuky.jade.wasm.common.runtime.WasmRuntime
import scodec.bits.ByteVector

import java.nio.charset.StandardCharsets
import java.time.Clock
import java.util.concurrent.atomic.AtomicReference

/** モジュールを 1 回呼ぶ間に頼まれたことです。
  *
  * @param sent 送るメッセージです
  * @param destination 移動先の受け入れエージェントです
  * @param quits 終了を頼まれたかどうかです
  * @param logged ログに出力する文です
  * @param saved `save` が渡した状態です
  * @param alarm 次に `wake` を呼ぶまでのミリ秒です。0 なら取り消しです
  */
private[wasm] final case class Step(
    sent: Seq[AclMessage],
    destination: Option[AgentId],
    quits: Boolean,
    logged: Seq[String],
    saved: Option[ByteVector],
    alarm: Option[Long]
)

private[wasm] object Step {
  val empty: Step = Step(Nil, None, false, Nil, None, None)
}

/** 動いているモジュールです。移動プロトコル（wiki の「WASM エージェントの移動プロトコル」）の「モジュールとホスト」のとおりに呼びます。
  *
  * どの呼び出しも、止まったり上限を超えたりすると、理由を `Left` で返します。その後は、もう使えません。
  */
private[wasm] final class Guest private (
    instance: WasmInstance,
    step: AtomicReference[Step],
    meters: Meters,
    limits: Limits
) extends AutoCloseable {
  def start(arguments: ByteVector): Either[String, Step] =
    call("start", arguments)

  def resume(data: ByteVector): Either[String, Step] =
    call("resume", data)

  def receive(message: AclMessage): Either[String, Step] =
    call("receive", Guest.bytes(AclCodec.encode(message)))

  /** タイマーの時刻が来ました。`wake_after` をインポートしたモジュールだけに呼びます。 */
  def wake(): Either[String, Step] =
    run(instance.call("wake", Nil))

  def save(): Either[String, ByteVector] =
    run(instance.call("save", Nil))
      .flatMap(_.saved.toRight("save did not hand over the state"))

  // 終わりは待ちません。終わらせるときは、もう呼び出しが無いからです
  override def close(): Unit = {
    instance.close()
  }

  private def call(name: String, data: ByteVector): Either[String, Step] =
    run({
      val length = data.length.toInt
      val at = if (length == 0) 0 else instance.call("alloc", Seq(length))
      if (length > 0) {
        require(at != 0, s"cannot allocate $length bytes")
        instance.memory.write(at, data)
      }
      instance.call(name, Seq(at, length))
    })

  private def run(body: => Any): Either[String, Step] = {
    step.set(Step.empty)
    meters.begin()
    Bounded.run(limits.step)(body).map(_ => step.get())
  }
}

private[wasm] object Guest {

  /** ホストの関数の、モジュール名です。プロトコルの版を表します。 */
  val Abi = "jade_agent_1"

  private val Required =
    Set("memory", "alloc", "start", "resume", "receive", "save")

  /** モジュールをロードし、エージェントのインスタンスを作ります。まだ動かしません。
    *
    * @param reach モジュールに使わせるものです
    */
  def load(
      runtime: WasmRuntime,
      code: ByteVector,
      reach: Reach,
      limits: Limits
  )(using clock: Clock): Either[String, Guest] = {
    val step = AtomicReference(Step.empty)
    val meters = Meters(limits)
    val host = HostFunctions(reach, limits, meters, step)
    Bounded
      .run(limits.step)({
        val module = runtime.load(code)
        // タイマーを使うモジュールは、起こされる関数もエクスポートします
        val awaited =
          Option.when(module.imports.contains(Abi -> "wake_after"))("wake")
        val missing = Required ++ awaited -- module.exports
        require(missing.isEmpty, s"does not export ${missing.mkString(", ")}")
        val unknown =
          module.imports -- host.map(offered => (offered.module, offered.name))
        require(
          unknown.isEmpty,
          s"imports ${unknown.map(_ + "." + _).mkString(", ")}"
        )
        module.instantiate(host, limits)
      })
      .map(new Guest(_, step, meters, limits))
  }

  private def bytes(text: String): ByteVector =
    ByteVector.view(text.getBytes(StandardCharsets.UTF_8))
}
