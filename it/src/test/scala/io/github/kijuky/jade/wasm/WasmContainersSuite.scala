package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.wasm.common.Counter
import jade.wrapper.AgentContainer

import java.util.logging.Level
import java.util.logging.Logger
import scala.annotation.tailrec
import scala.concurrent.duration.*
import scala.util.Try
import scala.util.Using

/** WASM のエージェントが、同じプラットフォームの JADE のコンテナーの間を、名前を変えずに移ります。 */
class WasmContainersSuite extends munit.FunSuite {
  Logger.getLogger("").setLevel(Level.OFF)

  /** `counter` は、`left` に居ます。`right` は、モジュールを持っていません。 */
  private def withContainers(admitted: String*)(
      body: (Desk, AgentContainer, AgentContainer) => Unit
  ): Unit =
    Using.resource(JadeNet(ContainerTools.freePort))(net => {
      val host = JadeNet.host("net")
      val left = net.container("left", host)
      val right = net.container("right", JadeNet.host(admitted*))
      left.acceptNewAgent("counter", WasmAgent(host, Counter.code)).start()
      assertEquals(net.desk.ask("counter", "add"), "count 1")
      body(net.desk, left, right)
    })

  private def has(container: AgentContainer, name: String): Boolean =
    Try(container.getAgent(name)).isSuccess

  /** `name` が `container` に移り終えるまで待ちます。 */
  @tailrec
  private def awaitIn(container: AgentContainer, name: String): Unit =
    if (!has(container, name)) {
      Thread.sleep(20)
      awaitIn(container, name)
    }

  test("モジュールが頼むと移り、続きから数えて、戻ってくる") {
    withContainers("net")((desk, left, right) => {
      assertEquals(desk.ask("counter", JadeNet.go("right")), "arrived 1")
      assert(has(right, "counter") && !has(left, "counter"))
      assertEquals(desk.ask("counter", "add"), "count 2")
      assertEquals(desk.ask("counter", JadeNet.go("left")), "arrived 2")
      assert(has(left, "counter") && !has(right, "counter"))
      assertEquals(desk.ask("counter", "add"), "count 3")
    })
  }

  test("自分の居るコンテナー、居ない相手、受け入れない相手へは移らず、元の場所で続く") {
    withContainers()((desk, left, _) => {
      assertEquals(
        desk.ask("counter", JadeNet.go("left")),
        "stayed 1 (reason already-present)"
      )
      assertEquals(
        desk.ask("counter", JadeNet.go("nowhere")),
        "stayed 1 (reason unreachable)"
      )
      assertEquals(
        desk.ask("counter", JadeNet.go("right")),
        "stayed 1 (reason unreachable)"
      )
      assertEquals(desk.ask("counter", "add"), "count 2")
      assert(has(left, "counter"))
    })
  }

  test("doMove と doClone でも、状態を保ったまま移り、クローンは別に数える") {
    withContainers("net")((desk, left, right) => {
      left.getAgent("counter").move(JadeNet.place("right"))
      awaitIn(right, "counter")
      assertEquals(desk.ask("counter", "add"), "count 2")
      right.getAgent("counter").clone(JadeNet.place("left"), "twin")
      awaitIn(left, "twin")
      assertEquals(desk.ask("twin", "add"), "count 3")
      assertEquals(desk.ask("counter", "add"), "count 3")
    })
  }

  test("何度も移る間に送っても、メッセージはなくならず、順番も変わらない") {
    withContainers("net")((desk, _, _) => {
      val rounds = 10
      val each = 20
      (1 to rounds).foreach(round => {
        (1 to each).foreach(_ => desk.tell("counter", "add"))
        desk.tell(
          "counter",
          JadeNet.go(if (round % 2 == 0) "left" else "right")
        )
        (1 to each).foreach(_ => desk.tell("counter", "add"))
      })
      val heard =
        Seq.fill(rounds * (each * 2 + 1))(desk.next(20.seconds).getOrElse(""))
      assertEquals(heard.count(_.startsWith("arrived")), rounds)
      assertEquals(
        heard.filter(_.startsWith("count")),
        (2 to rounds * each * 2 + 1).map(count => s"count $count")
      )
    })
  }
}
