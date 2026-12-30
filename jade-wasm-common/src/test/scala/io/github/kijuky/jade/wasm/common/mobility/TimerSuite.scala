package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.wasm.common.Counter

import scala.concurrent.duration.*

/** モジュールのタイマーです。通信と時計は偽物で、モジュールは実際のものを動かします。 */
class TimerSuite extends munit.FunSuite {
  private val go = "go (agent-identifier :name dock@b)"

  test("タイマーは、頼んだ時間が過ぎると 1 度だけ鳴り、頼み直すと前のものは取り消される") {
    val world = World.reliable("a")
    world.spawn("counter", "a")
    world.request("counter@a", "after 1000")
    world.advance(999.millis)(())
    assertEquals(world.answers.toSeq, Nil)
    world.advance(1.minute)(())
    assertEquals(world.answers.toSeq, Seq("woke 1"))

    world.request("counter@a", "after 1000")
    world.request("counter@a", "after 5000")
    world.request("counter@a", "add")
    world.advance(4999.millis)(())
    assertEquals(world.answers.toSeq.drop(1), Seq("count 2"))
    world.advance(1.second)(())
    assertEquals(world.answers.toSeq.drop(2), Seq("woke 3"))

    world.request("counter@a", "after 1000")
    world.request("counter@a", "after 0")
    world.advance(1.minute)(())
    assertEquals(world.answers.size, 3)
    // 短すぎるものは、最短の時間まで延ばします
    world.request("counter@a", "after 1")
    world.advance(100.millis)(())
    assertEquals(world.answers.size, 3)
    world.advance(5.millis)(())
    assertEquals(world.answers.last, "woke 4")
  }

  test("タイマーは移動先に運ばれず、移動できなければ、元の場所で鳴る") {
    val world = World.reliable("a", "b")
    world.spawn("counter", "a")
    world.request("counter@a", "after 1000")
    world.request("counter@a", go)
    world.advance(1.minute)(())
    assertEquals(world.answers.toSeq, Seq("arrived 0"))

    // 返事を待つ 30 秒の間に鳴る時刻が過ぎても、戻ってから鳴ります
    val silent =
      World(
        Seq("a", "b"),
        message => {
          if (Handoff.isPartOf(message)) Nil else Seq(1.milli)
        },
        _ => false,
        _ => Counter.permissions
      )
    silent.spawn("counter", "a")
    silent.request("counter@a", "after 1000")
    silent.request("counter@a", go)
    silent.advance(29.seconds)(())
    assertEquals(silent.answers.toSeq, Nil)
    silent.advance(2.seconds)(())
    assertEquals(
      silent.answers.toSeq,
      Seq("stayed 0 (reason timeout)", "woke 1")
    )
    silent.request("counter@a", "after 40000")
    silent.request("counter@a", go)
    silent.advance(39.seconds)(())
    assertEquals(silent.answers.size, 3)
    silent.advance(2.seconds)(())
    assertEquals(silent.answers.last, "woke 2")
  }
}
