package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.wasm.common.Counter

import scala.collection.mutable
import scala.concurrent.duration.*
import scala.util.Random

/** 移動の会話を、わざと失わせ、遅らせ、2 度届けます。 */
class LossyNetworkSuite extends munit.FunSuite {

  test("どこで途切れても、両方で動くことも、両方から消えることもない") {
    (1 to 300).foreach(seed => {
      val random = Random(seed)
      val healed = mutable.Set.empty[String]
      def network(message: AclMessage): Seq[FiniteDuration] =
        if (healed.nonEmpty || !Handoff.isPartOf(message)) Seq(1.milli)
        else
          random.nextInt(10) match {
            case 0 | 1 | 2 => Nil
            case 3 | 4     =>
              Seq(random.nextInt(60).seconds, random.nextInt(60).seconds)
            case 5 | 6 => Seq(random.nextInt(60).seconds)
            case _     => Seq(random.nextInt(100).millis)
          }
      val world =
        World(
          Seq("a", "b", "c"),
          network,
          message => {
            healed.isEmpty && Handoff.isPartOf(message) && random.nextInt(
              8
            ) == 0
          },
          _ => Counter.permissions
        )
      world.spawn("counter", "a")
      val counts =
        Wandering.counts(world, random, s"seed $seed")(() => healed += "yes")
      // 数が飛んだり戻ったりすれば、状態がどこかで分かれたか、失われています
      assertEquals(counts, (1 to counts.size), s"seed $seed")
    })
  }
}
