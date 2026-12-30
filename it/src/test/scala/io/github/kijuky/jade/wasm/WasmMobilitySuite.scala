package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.common.acl.AgentIdentifier
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.wasm.WasmAgents as PekkoWasm
import io.github.kijuky.jade.wasm.common.Counter

import scala.concurrent.duration.*

/** 同じ WASM のエージェントが、オリジナルの JADE と Pekko の間を、状態を持って HTTP で行き来します。 */
class WasmMobilitySuite extends munit.FunSuite {
  private val dock = WasmHosts.dock

  test("JADE で起動し、Pekko に移り、JADE に戻って、数え続ける") {
    val jadeHost = WasmHosts.accepting("pekko")
    WasmHosts.between(jadeHost, WasmHosts.accepting("jade"))(
      (jade, jadeId, pekko, judge) => {
        val agent = WasmAgent(jadeHost, Counter.code)
        agent.setArguments(Array("40"))
        jade.acceptNewAgent("counter", agent).start()
        val home = jadeId("counter")
        assertEquals(judge.ask(home, "add"), "count 41")

        val (away, arrived) = judge.move(home, pekko.agentId(dock))
        assertEquals((away.name, arrived), ("counter@pekko", "arrived 41"))
        assertEquals(judge.ask(away, "add"), "count 42")
        // 元の名前に送っても、移った先から返事が来ます
        judge.send(home, "add")
        val (from, forwarded) = judge.next()
        assertEquals((from.name, forwarded), ("counter@pekko", "count 43"))

        val (back, returned) = judge.move(away, jadeId(dock))
        assertEquals((back.name, returned), ("counter@jade", "arrived 43"))
        assertEquals(judge.ask(home, "add"), "count 44")
        assertEquals(judge.ask(away, "add"), "count 45")
        assertEquals(judge.ask(home, "after 200"), "woke 46")
      }
    )
  }

  test("Pekko で起動し、JADE に移る") {
    val pekkoHost = WasmHosts.accepting("jade")
    WasmHosts.between(WasmHosts.accepting("pekko"), pekkoHost)(
      (_, jadeId, pekko, judge) => {
        val home =
          ContainerTools.await(
            pekko.spawn(
              LocalName("counter"),
              PekkoWasm.agent(pekkoHost, Counter.code, "7")
            )
          )
        assertEquals(judge.ask(home, "after 200"), "woke 8")
        val (away, arrived) = judge.move(home, jadeId(dock))
        assertEquals((away.name, arrived), ("counter@jade", "arrived 8"))
        assertEquals(judge.ask(home, "add"), "count 9")
        assert(judge.ask(home, "where").startsWith("here 9 (agent-identifier"))
      }
    )
  }

  test("元の名前に届いた日本語のメッセージも、崩れずに転送される") {
    val jadeHost = WasmHosts.accepting("pekko")
    val pekkoHost = WasmHosts.accepting("jade")
    WasmHosts.between(jadeHost, pekkoHost)((jade, jadeId, pekko, judge) => {
      def echoed(home: AgentId): String = {
        val me = AgentIdentifier.write(pekko.agentId(LocalName("judge"))).render
        judge.ask(home, s"say (inform :receiver (set $me) :content こんにちは)")
      }
      jade
        .acceptNewAgent("east", WasmAgent(jadeHost, Counter.code))
        .start()
      judge.move(jadeId("east"), pekko.agentId(dock))
      assertEquals(echoed(jadeId("east")), "こんにちは")
      val west =
        ContainerTools.await(
          pekko.spawn(
            LocalName("west"),
            PekkoWasm.agent(pekkoHost, Counter.code)
          )
        )
      judge.move(west, jadeId(dock))
      assertEquals(echoed(west), "こんにちは")
    })
  }

  test("移った後に元のプラットフォームを止めても、移った先で動き続ける") {
    val jadeHost = WasmHosts.accepting("pekko")
    WasmHosts.between(jadeHost, WasmHosts.accepting("jade"))(
      (jade, jadeId, pekko, judge) => {
        jade
          .acceptNewAgent("counter", WasmAgent(jadeHost, Counter.code))
          .start()
        val (away, _) =
          judge.move(jadeId("counter"), pekko.agentId(dock))
        jade.getPlatformController.kill()
        assertEquals(judge.ask(away, "add"), "count 1")
        assertEquals(judge.ask(away, "add"), "count 2")
      }
    )
  }

  test("許していない相手からは受け入れず、エージェントは元の場所で続ける") {
    val jadeHost = WasmHosts.accepting("pekko")
    WasmHosts.between(jadeHost, WasmHosts.accepting())(
      (jade, jadeId, pekko, judge) => {
        jade.acceptNewAgent(
          "counter",
          WasmAgent(jadeHost, Counter.code)
        ).start()
        val home = jadeId("counter")
        val (from, stayed) = judge.move(home, pekko.agentId(dock))
        assertEquals(from.name, "counter@jade")
        assertEquals(stayed, "stayed 0 (reason not-allowed)")
        val nowhere =
          AgentId(
            "wasm-dock@nowhere",
            Seq(
              TransportAddress(
                s"http://127.0.0.1:${ContainerTools.freePort}/acc"
              )
            )
          )
        judge.move(home, nowhere) match {
          case (_, answer) =>
            assertEquals(answer, "stayed 0 (reason unreachable)")
        }
        assertEquals(judge.ask(home, "add"), "count 1")
      }
    )
  }

  test("止まらないエージェントだけが終わり、ほかのエージェントは動き続ける") {
    val pekkoHost = WasmHosts.accepting()
    WasmHosts.between(WasmHosts.accepting(), pekkoHost)(
      (_, _, pekko, judge) => {
        def start(name: String): AgentId =
          ContainerTools.await(
            pekko.spawn(
              LocalName(name),
              PekkoWasm.agent(pekkoHost, Counter.code)
            )
          )
        val stuck = start("stuck")
        val well = start("well")
        judge.send(stuck, "spin")
        assertEquals(judge.ask(well, "add"), "count 1")
        // 命令の数の上限まで動くと終わります。終わったエージェントへのメッセージには、AMS が FAILURE を返します
        Iterator
          .continually({
            judge.send(stuck, "add")
            judge.during(1.second)
          })
          .find(_.nonEmpty)
        judge.send(stuck, "add")
        val (from, _) = judge.next()
        assertEquals(from.name, "ams@pekko")
      }
    )
  }
}
