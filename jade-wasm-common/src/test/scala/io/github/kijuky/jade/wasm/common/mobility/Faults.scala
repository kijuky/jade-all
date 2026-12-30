package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.wasm.common.AgentStore
import scodec.bits.ByteVector

import scala.collection.concurrent.TrieMap
import scala.concurrent.duration.*
import scala.util.control.ControlThrowable

/** プロセスが、ここで落ちます。`Try` などでは捕まりません。 */
private[wasm] final class Crash extends ControlThrowable

/** プロセスが落ちるときを決めます。
  *
  * 落ちるのは、残す直前、残した直後、頼まれたことを 1 つ行う直前です。イベントの間で落ちるのは、次のイベントの前で落ちるのと同じです。
  *
  * @param falls プラットフォームが、いま落ちるかどうかです
  * @param downtime 起動し直すまでの時間です
  */
private[wasm] final class Faults(
    kept: Boolean,
    falls: String => Boolean,
    val downtime: () => FiniteDuration
) {
  private val stores = TrieMap.empty[String, MemoryStore]

  /** 落ちても残る場所です。起動し直しても、同じものを返します。 */
  def storeOf(platform: String): Option[AgentStore] =
    Option.when(kept)(
      stores.getOrElseUpdate(platform, MemoryStore(() => passing(platform)))
    )

  def passing(platform: String): Unit = {
    if (falls(platform)) throw Crash()
  }
}

private[wasm] object Faults {
  val none: Faults = Faults(false, _ => false, () => Duration.Zero)
}

/** 書く前と、書いた後に `passing` を呼びます。 */
private[wasm] final class MemoryStore(passing: () => Unit) extends AgentStore {
  val entries: TrieMap[String, ByteVector] = TrieMap.empty

  override def read(): Map[String, ByteVector] = entries.toMap

  override def write(key: String, data: ByteVector): Unit = {
    passing()
    entries.put(key, data)
    passing()
  }

  override def remove(key: String): Unit = {
    passing()
    entries.remove(key)
    passing()
  }

  override def close(): Unit = ()
}
