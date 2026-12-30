package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.wasm.common.AgentStore
import io.github.kijuky.jade.wasm.common.CodeHash
import scodec.bits.ByteVector

import java.nio.charset.StandardCharsets
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicReference
import java.util.concurrent.locks.Lock
import java.util.concurrent.locks.ReentrantReadWriteLock
import scala.collection.concurrent.TrieMap
import scala.util.Try

/** エージェントを [[AgentStore]] に残します。残す場所が無ければ、いつも書けたことにします。 */
private[wasm] final class Journal(store: Option[AgentStore]) {
  // 書いている途中では、閉じません
  private val gate = ReentrantReadWriteLock()
  private val closed = AtomicBoolean()

  private val found = store.fold[Map[String, ByteVector]](Map())(_.read())

  private val codes =
    TrieMap.from(found.collect {
      case (s"$hash.wasm", code) if CodeHash.of(code) == hash =>
        CodeHash(hash) -> code
    })

  private val left =
    AtomicReference(found.toSeq.collect { case (key @ s"$_.agent", written) =>
      RecordText.read(written).toRight(s"cannot read $key")
    })

  def isKept: Boolean = store.nonEmpty

  def isClosed: Boolean = closed.get()

  /** 前のプロセスが残したエージェントです。同じものを 2 度起動しないように、1 度だけ返します。読めないものは、理由を返します。 */
  def takeLeft(): Seq[Either[String, Record]] =
    left.getAndSet(Nil)

  def codeOf(hash: CodeHash): Option[ByteVector] =
    codes.get(hash)

  /** モジュールは、初めてのときだけ書きます。 */
  def write(record: Record, code: ByteVector): Journal.Outcome =
    attempt(store => {
      val hash = record.kind.hash
      if (!codes.contains(hash)) {
        store.write(s"$hash.wasm", code)
        codes.put(hash, code)
      }
      store.write(Journal.key(record.identity), RecordText.write(record))
    })

  def remove(identity: Identity): Journal.Outcome =
    attempt(_.remove(Journal.key(identity)))

  /** 残したものはそのままにします。後の書き込みは、すべて `Closed` になります。 */
  def close(): Unit =
    holding(gate.writeLock)({
      if (closed.compareAndSet(false, true)) store.foreach(_.close())
    })

  private def attempt(change: AgentStore => Unit): Journal.Outcome =
    holding(gate.readLock)({
      if (closed.get()) Journal.Outcome.Closed
      else
        Try(store.foreach(change)).fold(
          problem => Journal.Outcome.Failed(problem.toString),
          _ => Journal.Outcome.Done
        )
    })

  private def holding[A](lock: Lock)(body: => A): A = {
    lock.lock()
    try body
    finally lock.unlock()
  }
}

private[wasm] object Journal {
  enum Outcome {
    case Done

    /** 書けませんでした。前の内容が残っています。 */
    case Failed(problem: String)

    /** もう閉じています。 */
    case Closed
  }

  // identity は相手が書いたものなので、そのままファイルの名前にはしません
  private def key(identity: Identity): String = {
    val bytes = ByteVector.view(identity.getBytes(StandardCharsets.UTF_8))
    s"${CodeHash.of(bytes)}.agent"
  }
}
