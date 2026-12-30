package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.wasm.common.Counter

import java.util.logging.Level
import java.util.logging.Logger
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** 同じプラットフォームのコンテナーの間を移る途中で、片方の JVM を強制終了します。
  *
  * `left` はテストの JVM に、`right` は別の JVM に居ます。
  */
class WasmContainerCrashSuite extends munit.FunSuite {
  Logger.getLogger("").setLevel(Level.OFF)

  override val munitTimeout: Duration = 5.minutes

  /** `counter` を、`right` に移します。
    *
    * @param committed メインコンテナーがロケーションを書き換えた直後に呼びます
    */
  private def killingTarget(stuckAt: String)(
      committed: CrashHost.Running => Unit
  ): Unit =
    Using.resource(JadeNet(ContainerTools.freePort))(net => {
      val right = CrashHost(net.port)
      val host = JadeNet.host("net")
      val left = net.container("left", host)
      Using.resource(right.start("container", stuckAt))(running => {
        left
          .acceptNewAgent(
            "counter",
            CommittingAgent(host, Counter.code, () => committed(running))
          )
          .start()
        assertEquals(net.desk.ask("counter", "add"), "count 1")
        net.desk.tell("counter", JadeNet.go("right"))
        running.killWhenStuck()
      })
      assertAlone(net, right)
    })

  /** `right` で起動した `counter` を、`left` に移します。 */
  private def killingSource(stuckAt: String): Unit =
    Using.resource(JadeNet(ContainerTools.freePort))(net => {
      val right = CrashHost(net.port)
      net.container("left", JadeNet.host("net"))
      Using.resource(right.start("counter", stuckAt))(running => {
        assertEquals(net.desk.ask("counter", "add"), "count 1")
        net.desk.tell("counter", JadeNet.go("left"))
        running.killWhenStuck()
      })
      assertAlone(net, right)
    })

  private def assertAlone(net: JadeNet, right: CrashHost): Unit =
    Using.resource(right.start("container", ""))(again => {
      Alone.check(again.output)(() => net.desk.tell("counter", "add"))(
        net.desk.during
      )
    })

  Seq("crossing before", "crossing after", "settled before", "settled after")
    .foreach(stuckAt => {
      test(s"移動先を、$stuckAt に強制終了しても、続きから動く") {
        killingTarget(stuckAt)(_ => ())
      }
    })

  test("移動先を、ロケーションを書き換えた直後に強制終了しても、続きから動く") {
    killingTarget("")(_.kill())
    // JADE は、移り終えたのに終わらないスレッドを残すので、終わらせています
    val left =
      Thread.getAllStackTraces.keySet.asScala.filter(_.getName == "counter")
    assertEquals(left.toSet, Set.empty[Thread])
  }

  Seq("crossing before", "crossing after", "committed", "removed before")
    .foreach(stuckAt => {
      test(s"移動元を、$stuckAt に強制終了しても、続きから動く") {
        killingSource(stuckAt)
      }
    })
}
