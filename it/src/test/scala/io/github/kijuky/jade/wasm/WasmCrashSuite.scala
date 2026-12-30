package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.wasm.common.Counter
import io.github.kijuky.jade.wasm.common.WasmHost
import io.github.kijuky.jade.wasm.common.runtime.EndiveRuntime

import scala.concurrent.duration.*
import scala.util.Using

/** 移動の途中で、実際に JVM を強制終了します。起動し直すと、エージェントは 1 つだけで、続きから動きます。 */
class WasmCrashSuite extends munit.FunSuite {
  // 別の JVM を、段階ごとに 2 回ずつ起動します
  override val munitTimeout: Duration = 5.minutes

  /** 行きも帰りも残る JADE の `counter` を、別の JVM の `far` に移します。 */
  private def withCounter(
      body: (CrashHost, AgentId, AgentId, Judge) => Unit
  ): Unit = {
    val jadeHost =
      WasmHost(
        EndiveRuntime,
        WasmHosts.admitting(Counter.code, "far"),
        CrashMain.limits
      )
    WasmHosts.between(jadeHost, WasmHosts.accepting())(
      (jade, jadeId, _, judge) => {
        jade
          .acceptNewAgent("counter", WasmAgent(jadeHost, Counter.code))
          .start()
        assertEquals(judge.ask(jadeId("counter"), "add"), "count 1")
        body(
          CrashHost(ContainerTools.freePort),
          jadeId("counter"),
          jadeId(WasmHosts.dock),
          judge
        )
      }
    )
  }

  private def assertAlone(judge: Judge, names: AgentId*)(
      hint: => String
  ): Unit =
    Alone.check(hint)(() => names.foreach(judge.send(_, "add")))(judge.during)

  private def killingTarget(kind: String, stuckAt: String): Unit =
    withCounter((far, home, _, judge) => {
      Using.resource(far.start(kind, stuckAt))(running => {
        judge.go(home, far.agent(WasmHosts.dock))
        running.killWhenStuck()
      })
      Using.resource(far.start(kind, ""))(again => {
        assertAlone(judge, home, far.agent("counter"))(again.output)
      })
    })

  private def killingSource(kind: String, stuckAt: String): Unit =
    withCounter((far, home, homeDock, judge) => {
      Using.resource(far.start(kind, stuckAt))(running => {
        val (away, arrived) =
          judge.move(home, far.agent(WasmHosts.dock))
        assertEquals((away.name, arrived), ("counter@far", "arrived 1"))
        judge.go(far.agent("counter"), homeDock)
        running.killWhenStuck()
      })
      Using.resource(far.start(kind, ""))(again => {
        assertAlone(judge, home, far.agent("counter"))(again.output)
      })
    })

  private val moments = Seq("before", "after")

  for {
    stage <- Seq("awaited", "settled")
    moment <- moments
  } test(s"移動先の JADE を、$stage を残す $moment に強制終了しても、続きから動く") {
    killingTarget("jade", s"$stage $moment")
  }

  for {
    stage <- Seq("leaving", "departed", "confirmed")
    moment <- moments
  } test(s"移動元の JADE を、$stage を残す $moment に強制終了しても、続きから動く") {
    killingSource("jade", s"$stage $moment")
  }

  Seq("pekko", "zio").foreach(kind => {
    test(s"移動先の $kind を強制終了しても、続きから動く") {
      killingTarget(kind, "awaited after")
    }

    test(s"移動元の $kind を強制終了しても、続きから動く") {
      killingSource(kind, "departed after")
    }
  })
}
