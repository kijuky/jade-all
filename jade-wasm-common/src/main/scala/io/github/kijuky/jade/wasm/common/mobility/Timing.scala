package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.wasm.common.Guest
import io.github.kijuky.jade.wasm.common.Step

import java.time.temporal.ChronoUnit
import scala.concurrent.duration.*

/** モジュールのタイマーです。
  *
  * 移動の手順も同じ [[Effect.WakeAfter]] を使うので、モジュールの時刻を別に覚えておきます。
  */
private[mobility] trait Timing {
  self: Resident =>

  /** 起こされました。モジュールの時刻なら `wake` を呼びます。 */
  def ring(guest: Guest): Turn =
    if (alarm.exists(!_.isAfter(host.clock.instant)))
      copy(alarm = None).stepped(guest.wake())
    else Turn(this, remind)

  /** 覚えている時刻に、起こしてもらいます。 */
  def remind: Seq[Effect] =
    alarm.toSeq.map(at => {
      val left = ChronoUnit.MILLIS.between(host.clock.instant, at)
      Effect.WakeAfter(left.max(0).millis)
    })

  /** モジュールが頼んだ時刻を覚えます。前のものは取り消します。 */
  def arranged(step: Step): Resident =
    step.alarm.fold(self)(delay => {
      val nap = delay.max(host.limits.nap.toMillis)
      val at = host.clock.instant.plusMillis(nap)
      copy(alarm = Option.when(delay > 0)(at))
    })
}
