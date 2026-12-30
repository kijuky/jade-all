package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.wasm.common.Counter
import zio.ZIO

/** 同じ WASM のエージェントが、JADE、ZIO、Pekko を順に回ります。 */
class WasmZioSuite extends munit.FunSuite {
  private val dock = WasmHosts.dock

  test("JADE から ZIO へ、ZIO から Pekko へ移り、JADE に戻って、数え続ける") {
    val jadeHost = WasmHosts.accepting("pekko")
    val zioHost = WasmHosts.accepting("jade")
    WasmHosts.between(jadeHost, WasmHosts.accepting("zio"))(
      (jade, jadeId, pekko, judge) => {
        jade
          .acceptNewAgent("counter", WasmAgent(jadeHost, Counter.code))
          .start()
        WasmHosts.onZio(zioHost)((_, zioDock) => {
          ZIO.attemptBlocking({
            val home = jadeId("counter")
            assertEquals(judge.ask(home, "add"), "count 1")
            val (first, arrived) = judge.move(home, zioDock)
            assertEquals((first.name, arrived), ("counter@zio", "arrived 1"))
            assertEquals(judge.ask(first, "add"), "count 2")
            assertEquals(judge.ask(first, "after 200"), "woke 3")
            val (second, onward) = judge.move(first, pekko.agentId(dock))
            assertEquals(
              (second.name, onward),
              ("counter@pekko", "arrived 3")
            )
            // JADE から ZIO、ZIO から Pekko へと転送されます
            assertEquals(judge.ask(home, "add"), "count 4")
            val (last, returned) = judge.move(second, jadeId(dock))
            assertEquals((last.name, returned), ("counter@jade", "arrived 4"))
          })
        })
      }
    )
  }
}
