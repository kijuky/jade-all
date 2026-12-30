package io.github.kijuky.jade.load

import java.time.Clock
import java.time.Instant
import java.time.temporal.ChronoUnit
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicLongArray
import java.util.concurrent.atomic.LongAdder

/** 送ったメッセージと、返ってきた応答の数です。 */
private[load] final class Tally(clock: Clock) {
  private val sent = LongAdder()
  private val answered = LongAdder()
  private val failed = LongAdder()
  private val disordered = LongAdder()
  private val stopping = AtomicBoolean()

  // 往復の時間の分布です。1 段ごとに 2 の 4 乗根倍になります
  private val latencies = AtomicLongArray(160)

  def now: Long =
    ChronoUnit.MICROS.between(Instant.EPOCH, clock.instant())

  def sending(count: Int): Unit =
    sent.add(count)

  def answer(startedAt: Long, inOrder: Boolean): Unit = {
    val micros = math.max(1L, now - startedAt)
    val step = (4 * math.log(micros.toDouble) / math.log(2)).toInt
    latencies.incrementAndGet(math.min(step, latencies.length - 1))
    if (!inOrder) disordered.increment()
    answered.increment()
  }

  def fail(): Unit =
    failed.increment()

  /** この後は、新しいメッセージを送りません。 */
  def stop(): Unit =
    stopping.set(true)

  def stopped: Boolean =
    stopping.get()

  def settled: Long =
    answered.sum + failed.sum

  /** 応答も FAILURE も返ってきていない数です。 */
  def missing: Long =
    sent.sum - settled

  /** 全部の応答が、送った順に返ってきたかどうかです。 */
  def sound: Boolean =
    missing == 0 && failed.sum == 0 && disordered.sum == 0

  // disordered は、送った順に届かなかった数です
  def report: Map[String, String] =
    Map(
      "sent" -> sent.sum.toString,
      "answered" -> answered.sum.toString,
      "failed" -> failed.sum.toString,
      "missing" -> missing.toString,
      "disordered" -> disordered.sum.toString,
      "p50" -> millis(0.5),
      "p99" -> millis(0.99),
      "max" -> millis(1.0)
    )

  private def millis(share: Double): String = {
    val counts =
      Seq.tabulate(latencies.length)(latencies.getAcquire)
    val wanted = math.max(1L, (counts.sum * share).toLong)
    val step = counts.scanLeft(0L)(_ + _).drop(1).indexWhere(_ >= wanted)
    if (step < 0) "-"
    else f"${math.pow(2, (step + 1) / 4.0) / 1000}%.1fms"
  }
}
