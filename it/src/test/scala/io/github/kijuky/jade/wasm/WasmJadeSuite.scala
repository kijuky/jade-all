package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.pekko.interop.JadeReadyAgent
import io.github.kijuky.jade.wasm.common.AgentCode
import io.github.kijuky.jade.wasm.common.Counter
import scodec.bits.ByteVector

import java.nio.file.Files
import scala.util.Using

/** オリジナルの JADE の側の、別の JVM との移動、種類の名前での起動、大きいモジュールです。 */
class WasmJadeSuite extends munit.FunSuite {
  private val dock = WasmHosts.dock

  test("別の JVM の JADE に移り、戻ってくる") {
    val jadeHost = WasmHosts.accepting("far")
    WasmHosts.between(jadeHost, WasmHosts.accepting())(
      (jade, jadeId, _, judge) => {
        val address = s"http://127.0.0.1:${ContainerTools.freePort}/acc"
        val ready = Files.createTempDirectory("far").resolve("ready")
        val agents =
          s"$dock:${classOf[RemoteDock].getName};ready:${classOf[JadeReadyAgent].getName}($ready)"
        val far =
          JadeProcesses.boot(
            Seq(
              "-host",
              "127.0.0.1",
              "-port",
              ContainerTools.freePort.toString,
              "-platform-id",
              "far",
              "-mtps",
              s"jade.mtp.http.MessageTransportProtocol($address)",
              "-agents",
              agents
            )
          )
        Using.resource(JadeProcesses.jadeResource(far))(_ => {
          val started =
            Iterator
              .continually(Files.exists(ready))
              .tapEach(found => if (!found) Thread.sleep(100))
              .take(300)
              .contains(true)
          assert(started, JadeProcesses.outputs().mkString)
          jade
            .acceptNewAgent("counter", WasmAgent(jadeHost, Counter.code))
            .start()
          val home = jadeId("counter")
          assertEquals(judge.ask(home, "add"), "count 1")
          val farDock = AgentId(s"$dock@far", Seq(TransportAddress(address)))
          val (away, arrived) = judge.move(home, farDock)
          assertEquals((away.name, arrived), ("counter@far", "arrived 1"))
          assertEquals(judge.ask(away, "add"), "count 2")
          val (back, returned) = judge.move(away, jadeId(dock))
          assertEquals((back.name, returned), ("counter@jade", "arrived 2"))
        })
      }
    )
  }

  test("JADE の create-agent に、クラス名の代わりに種類の名前を書いて起動できる") {
    val jadeHost = WasmHosts.accepting()
    jadeHost.add(Counter.code)
    WasmHosts.between(jadeHost, WasmHosts.accepting())(
      (jade, jadeId, _, judge) => {
        Using.resource(WasmAgents.register(jadeHost))(_ => {
          jade
            .createNewAgent("counter", Counter.code.kind.toString, Array("5"))
            .start()
          assertEquals(judge.ask(jadeId("counter"), "add"), "count 6")
        })
      }
    )
  }

  test("数 MB のモジュールも運べる") {
    // 読み飛ばされる節を足して、大きくします
    val size = 3 * 1024 * 1024
    val section =
      ByteVector(0, 0x80 | (size & 0x7f), 0x80 | (size >> 7 & 0x7f)) ++
        ByteVector(0x80 | (size >> 14 & 0x7f), size >> 21) ++
        ByteVector(1, 'x') ++ ByteVector.fill(size - 2)(7)
    val large =
      AgentCode(
        "Large",
        "",
        Counter.code.bytes ++ section,
        Counter.code.needs
      )
    val jadeHost = WasmHosts.accepting(large, "pekko")
    val pekkoHost = WasmHosts.accepting(large, "jade")
    WasmHosts.between(jadeHost, pekkoHost)((jade, jadeId, pekko, judge) => {
      jade.acceptNewAgent("large", WasmAgent(jadeHost, large)).start()
      val (away, arrived) =
        judge.move(jadeId("large"), pekko.agentId(dock))
      assertEquals((away.name, arrived), ("large@pekko", "arrived 0"))
      val (back, returned) = judge.move(away, jadeId(dock))
      assertEquals((back.name, returned), ("large@jade", "arrived 0"))
    })
  }
}
