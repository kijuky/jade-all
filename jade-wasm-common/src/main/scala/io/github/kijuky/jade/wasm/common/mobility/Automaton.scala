package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import scodec.bits.ByteVector

import java.time.Instant
import scala.concurrent.duration.FiniteDuration

/** 実行環境によらないエージェントです。通信も時間待ちもせず、してほしいことを [[Effect]] で返します。
  *
  * JADE、Pekko などの実装は、イベントを順に渡し、返ったことを順に行います。
  */
private[jade] trait Automaton {

  /** エージェントとして起動した直後です。 */
  def begin: Reaction

  def receive(message: AclMessage): Reaction

  /** [[Effect.WakeAfter]] の時間が過ぎました。 */
  def wake: Reaction

  /** エージェントが終わりました。どんな終わり方でも、最後の姿に対して 1 度呼びます。 */
  def close(): Unit

  // 同じプラットフォームのほかのコンテナーへの移動です。運べる実行環境だけが使います

  /** ほかのコンテナーに運ぶバイト列です。移動やクローンができないときは、理由です。
    *
    * @param leaving クローンではなく、移動するかどうかです
    */
  def pack(leaving: Boolean): Either[String, ByteVector]

  /** 移れなかったので、ここで続けます。 */
  def stranded(reason: Reason): Reaction

  /** 移り終えました。`close` の代わりに呼びます。 */
  def departed(): Unit
}

/** イベントに対する答えです。 */
private[jade] final case class Reaction(
    next: Automaton,
    effects: Seq[Effect]
)

private[jade] enum Effect {
  case Send(message: AclMessage)

  /** `delay` の後に `wake` を呼びます。前に頼んだものは取り消します。 */
  case WakeAfter(delay: FiniteDuration)

  /** 同じプラットフォームに、`name` のエージェントを起動します。できなければ `refused` を呼び、メッセージが返れば送ります。
    *
    * `refused` には、その名前のエージェントがほかに居ることが確かなら `true` を渡します。
    */
  case Spawn(
      name: LocalName,
      agent: Automaton,
      refused: Boolean => Option[AclMessage]
  )

  /** このエージェントを、同じプラットフォームの `dock` の居るコンテナーに運びます。できなければ `stranded` を呼びます。
    *
    * @param until これまでに `dock` が見つからなければ、できなかったことにします
    */
  case Carry(dock: AgentId, until: Instant)

  case Log(text: String)

  /** エージェントを終えます。 */
  case Stop
}
