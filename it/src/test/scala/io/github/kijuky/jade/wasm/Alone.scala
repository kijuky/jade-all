package io.github.kijuky.jade.wasm

import munit.Assertions
import munit.Location

import scala.concurrent.duration.*

/** `count 1` まで数えたカウンターが、消えも、2 つにもなっていないことを確かめます。 */
private object Alone extends Assertions {

  /** 続きの数を答えます。2 つ動いていれば、同じ数が 2 度返ります。
    *
    * @param ask `add` を頼みます。前のプロセスへの接続で送ったものは届かないことがあるので、何度か頼みます
    * @param during 決めた時間の間に届いた答えです
    */
  def check(hint: => String)(
      ask: () => Unit
  )(during: FiniteDuration => Seq[String])(using Location): Unit = {
    val answers =
      Seq
        .fill(5)(ask)
        .flatMap(ask => {
          ask()
          during(1.second)
        }) ++ during(3.seconds)
    val counts =
      answers.collect { case s"count $number" => number.toInt }
    assert(counts.nonEmpty, s"lost: $hint")
    assertEquals(counts, (2 until 2 + counts.size), hint)
  }
}
