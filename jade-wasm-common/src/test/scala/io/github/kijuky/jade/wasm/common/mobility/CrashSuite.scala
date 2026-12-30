package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.wasm.common.Counter

import java.util.concurrent.atomic.AtomicInteger
import scala.collection.mutable
import scala.concurrent.duration.*
import scala.util.Random

/** 移動の途中で、プロセスを落とします。エージェントを残しておけば、起動し直すと続きます。 */
class CrashSuite extends munit.FunSuite {
  private def go(platform: String): String =
    s"go (agent-identifier :name dock@$platform)"

  private def counts(world: World): Seq[Int] =
    world.answers.toSeq.collect { case s"count $number" => number.toInt }

  /** 起動してから `a` から `b` に移り、`a` に戻るまでに、`fallen` が `at` 番目に落ちられるときに 1 度だけ落とします。落ちたかどうかを返します。 */
  private def roundTrip(fallen: String, at: Int): Boolean = {
    val passed = AtomicInteger()
    val armed = mutable.Set.empty[String]
    val faults =
      Faults(
        true,
        platform => {
          armed.contains(platform) && passed.incrementAndGet() == at
        },
        () => 10.seconds
      )
    val world =
      World(
        Seq("a", "b"),
        _ => Seq(1.milli),
        _ => false,
        _ => Counter.permissions,
        faults
      )
    val hint = s"$fallen fell at $at"
    def alone(): Unit = assert(world.running.size <= 1, hint)
    world.spawn("counter", "a")
    world.request("counter@a", "add")
    world.advance(1.second)(alone())
    armed += fallen
    Seq("b", "a").foreach(platform => {
      world.running.foreach(world.request(_, go(platform)))
      world.advance(2.minutes)(alone())
      assertEquals(world.running.size, 1, hint)
    })
    armed.clear()
    world.running.foreach(world.request(_, "add"))
    world.advance(1.second)(alone())
    assertEquals(counts(world), Seq(1, 2), hint)
    passed.get() >= at
  }

  Seq("a" -> "移動元で、戻り先", "b" -> "移動先で、次の移動元").foreach((fallen, role) => {
    test(s"${role}の側が、どの段階の前後で落ちても、1 つだけが続きから動く") {
      // 落ちる所が無くなるまで、1 つずつずらします
      val moments = Iterator.from(1).takeWhile(roundTrip(fallen, _)).size
      assert(moments > 20, s"only $moments moments")
    }
  })

  test("通信が途切れ、どちらのプロセスが何度落ちても、両方で動くことも、両方から消えることもない") {
    (1 to 300).foreach(seed => {
      val random = Random(seed)
      val healed = mutable.Set.empty[String]
      val world =
        World(
          Seq("a", "b", "c"),
          message => {
            if (healed.nonEmpty || !Handoff.isPartOf(message)) Seq(1.milli)
            else
              random.nextInt(6) match {
                case 0 => Nil
                case 1 =>
                  Seq(random.nextInt(60).seconds, random.nextInt(60).seconds)
                case _ => Seq(random.nextInt(100).millis)
              }
          },
          message => {
            healed.isEmpty && Handoff.isPartOf(message) &&
            random.nextInt(8) == 0
          },
          _ => Counter.permissions,
          Faults(
            true,
            _ => healed.isEmpty && random.nextInt(25) == 0,
            () => random.nextInt(90).seconds
          )
        )
      // 起動の途中で落ちると、まだ残っていないことがあります
      healed += "starting"
      world.spawn("counter", "a")
      healed.clear()
      val answered =
        Wandering.counts(world, random, s"seed $seed")(() => healed += "yes")
      // 落ちる直前の返事は届かないことがありますが、同じ数を 2 度答えたり、戻ったりはしません
      assertEquals(answered, answered.distinct.sorted, s"seed $seed")
    })
  }

  test("モジュールのタイマーは、落ちている間に時刻が過ぎても、起動し直すと鳴る") {
    val armed = mutable.Set.empty[String]
    val world =
      World(
        Seq("a"),
        _ => Seq(1.milli),
        _ => false,
        _ => Counter.permissions,
        Faults(true, armed.remove, () => 1.minute)
      )
    world.spawn("counter", "a")
    Seq("after 90000" -> 60.seconds, "after 30000" -> 40.seconds)
      .foreach((request, quiet) => {
        val before = world.answers.size
        world.request("counter@a", request)
        world.advance(1.second)(())
        // 次に何かを残すときに落ちます
        armed += "a"
        world.request("counter@a", "where")
        world.advance(quiet)(())
        assertEquals(world.answers.size, before)
        world.advance(1.minute)(())
        assert(world.answers.last.startsWith("woke"), world.answers)
      })
  }

  test("残す場所が無ければ、落ちたプロセスのエージェントは失われる") {
    val armed = mutable.Set.empty[String]
    val world =
      World(
        Seq("a"),
        _ => Seq(1.milli),
        _ => false,
        _ => Counter.permissions,
        Faults(false, armed.remove, () => 1.second)
      )
    world.spawn("counter", "a")
    armed += "a"
    world.request("counter@a", "add")
    world.advance(1.minute)(())
    assertEquals(world.names, Set("dock@a"))
  }
}
