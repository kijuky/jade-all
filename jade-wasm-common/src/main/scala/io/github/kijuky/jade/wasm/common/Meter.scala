package io.github.kijuky.jade.wasm.common

import java.time.Clock
import java.time.Duration
import java.time.Instant
import java.util.concurrent.atomic.AtomicReference

/** モジュールの、送信とログの量です。別々に数えます。 */
private[wasm] final class Meters(limits: Limits)(using clock: Clock) {
  val sent: Meter = Meter(limits)
  val logged: Meter = Meter(limits)

  /** 次の呼び出しを始めます。 */
  def begin(): Unit = {
    sent.begin()
    logged.begin()
  }
}

/** 量を数え、上限を超えるものを拒否します。 */
private[wasm] final class Meter(limits: Limits)(using clock: Clock) {
  private val used =
    AtomicReference(Meter.Used(Quota(0, 0), Quota(0, 0), clock.instant))

  def begin(): Unit = {
    used.updateAndGet(_.copy(call = Quota(0, 0)))
  }

  /** 上限に収まるときだけ、数えます。 */
  def take(amount: Quota): Boolean = {
    val before = current
    val fits = allows(before, amount)
    if (fits)
      used.set(
        before.copy(
          call = before.call + amount,
          minute = before.minute + amount
        )
      )
    fits
  }

  /** 数えずに、上限に収まるかだけを調べます。 */
  def allows(amount: Quota): Boolean =
    allows(current, amount)

  private def allows(before: Meter.Used, amount: Quota): Boolean =
    (before.call + amount).within(limits.perCall) &&
      (before.minute + amount).within(limits.perMinute)

  private def current: Meter.Used = {
    val now = clock.instant
    val before = used.get()
    if (now.isBefore(before.since.plus(Meter.Minute))) before
    else before.copy(minute = Quota(0, 0), since = now)
  }
}

private object Meter {
  private val Minute = Duration.ofMinutes(1)

  /** @param since 今の 1 分を数え始めた時刻です */
  private final case class Used(call: Quota, minute: Quota, since: Instant)
}
