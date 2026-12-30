package io.github.kijuky.jade.zio

import zio.Duration
import zio.ZIO

/** JADE の振る舞い（Behaviour）を、ZIO の組み合わせで書くためのものです。
  *
  * どれも ZIO の値を返すので、`<&>` や `zipPar` で並べると、1 つのエージェントで同時に動かせます。
  * 振る舞いごとに [[MessageTemplate]] で受け取るメッセージを分ければ、取り合いになりません。
  */
object Behaviour {

  /** 止めるまで繰り返します。JADE の `CyclicBehaviour` です。 */
  def cyclic[R, E](step: ZIO[R, E, Any]): ZIO[R, E, Nothing] =
    step.forever

  /** `period` ごとに `step` を動かします。最初の `step` も `period` の後です。JADE の `TickerBehaviour` です。 */
  def ticker[R, E](period: Duration)(step: ZIO[R, E, Any]): ZIO[R, E, Nothing] =
    step.delay(period).forever

  /** `delay` の後に 1 回だけ動かします。JADE の `WakerBehaviour` です。 */
  def waker[R, E, A](delay: Duration)(step: ZIO[R, E, A]): ZIO[R, E, A] =
    step.delay(delay)
}
