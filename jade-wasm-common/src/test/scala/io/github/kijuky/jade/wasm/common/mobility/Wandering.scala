package io.github.kijuky.jade.wasm.common.mobility

import munit.Assertions
import munit.Location

import scala.concurrent.duration.*
import scala.util.Random

/** `counter` に、数えることと、`a`、`b`、`c` のどれかへ移ることを、何度も頼みます。 */
private object Wandering extends Assertions {

  /** 動いているものは、いつも 1 つまでで、最後には 1 つです。答えた数を返します。
    *
    * @param heal 通信やプロセスを、直します
    */
  def counts(world: World, random: Random, hint: String)(
      heal: () => Unit
  )(using Location): Seq[Int] = {
    def alone(): Unit =
      assert(world.running.size <= 1, s"$hint: ${world.running}")
    (1 to 6).foreach(_ => {
      val target = Seq("a", "b", "c")(random.nextInt(3))
      world.running.foreach(name => {
        world.request(name, "add")
        world.request(name, s"go (agent-identifier :name dock@$target)")
      })
      world.advance(random.nextInt(90).seconds)(alone())
    })
    heal()
    world.advance(5.minutes)(alone())
    assertEquals(world.running.size, 1, hint)
    world.running.foreach(world.request(_, "add"))
    world.advance(1.second)(alone())
    world.answers.toSeq.collect { case s"count $number" => number.toInt }
  }
}
