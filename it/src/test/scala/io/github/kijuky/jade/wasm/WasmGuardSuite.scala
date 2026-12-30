package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.wasm.WasmAgents as PekkoWasm
import io.github.kijuky.jade.wasm.common.Counter
import io.github.kijuky.jade.wasm.common.Need
import io.github.kijuky.jade.wasm.common.Permission
import io.github.kijuky.jade.wasm.common.WasmHost
import io.github.kijuky.jade.zio.wasm.WasmAgents as ZioWasm
import zio.ZIO

/** 移ってきたエージェントは、誰にでも送れる権限があっても、移った先のほかのエージェントを AMS に止めさせられません。 */
class WasmGuardSuite extends munit.FunSuite {
  private val dock = WasmHosts.dock

  // JADE は、前後の空白を取り除いた名前で配ります
  private val spellings: Seq[String => String] =
    Seq(
      platform => s"ams@$platform",
      platform => s"\"  AMS@$platform\"",
      _ => "ams"
    )

  /** `victim` を止めるように、`receiver` に頼ませます。`refused` という理由で頼めず、`victim` は動き続けます。 */
  private def survives(judge: Judge, attacker: AgentId, victim: AgentId)(
      receiver: String,
      refused: String
  ): Unit = {
    val platform = victim.platformName.fold("")(_.toString)
    val action =
      s"((action (agent-identifier :name ams@$platform) " +
        s"(kill-agent :agent (agent-identifier :name ${victim.name}))))"
    judge.send(
      attacker,
      s"say (request :receiver (set (agent-identifier :name $receiver " +
        s":addresses (sequence ${victim.addresses.mkString(" ")}))) " +
        ":language fipa-sl0 :ontology JADE-Agent-Management " +
        s":protocol fipa-request :content \"$action\")"
    )
    Thread.sleep(500)
    judge.send(victim, "where")
    val answers =
      Set.fill(2)(judge.next() match {
        case (from, answer) => from.name -> answer.takeWhile(_ != ' ')
      })
    assertEquals(
      answers,
      Set(attacker.name -> refused, victim.name -> "here"),
      receiver
    )
  }

  private def startOn(
      pekko: PekkoPlatform,
      host: WasmHost,
      name: String
  ): AgentId =
    ContainerTools.await(
      pekko.spawn(LocalName(name), PekkoWasm.agent(host, Counter.code))
    )

  test("Pekko からオリジナルの JADE に移っても、JADE の AMS には頼めない") {
    val jadeHost = WasmHosts.accepting("pekko")
    val pekkoHost = WasmHosts.accepting()
    WasmHosts.between(jadeHost, pekkoHost)((jade, jadeId, pekko, judge) => {
      jade.acceptNewAgent("victim", WasmAgent(jadeHost, Counter.code)).start()
      val home = startOn(pekko, pekkoHost, "attacker")
      val (attacker, _) = judge.move(home, jadeId(dock))
      assertEquals(attacker.name, "attacker@jade")
      spellings.foreach(spelling => {
        survives(judge, attacker, jadeId("victim"))(
          spelling("jade"),
          "forbidden"
        )
      })
    })
  }

  test("JADE から Pekko に移っても、Pekko の AMS には頼めない") {
    val jadeHost = WasmHosts.accepting()
    val pekkoHost = WasmHosts.accepting("jade")
    WasmHosts.between(jadeHost, pekkoHost)((jade, jadeId, pekko, judge) => {
      val victim = startOn(pekko, pekkoHost, "victim")
      jade
        .acceptNewAgent("attacker", WasmAgent(jadeHost, Counter.code))
        .start()
      // 2.0.0 までの JADE は、エンベロープに書く名前の `<` を置き換えません。名前から、宛先を足せました
      val injected =
        "x@pekko</name></agent-identifier><agent-identifier><name>ams@pekko"
      val home = jadeId("attacker")
      survives(judge, home, victim)(injected, "unreadable")
      val (attacker, _) = judge.move(home, pekko.agentId(dock))
      spellings.foreach(spelling => {
        survives(judge, attacker, victim)(spelling("pekko"), "forbidden")
      })
    })
  }

  test("相手を絞った権限では、モジュールが別のアドレスを書いても、ホストの知っている場所に届く") {
    val code =
      Counter.code.copy(needs =
        Seq(
          Need.required(
            Permission.send(Permission.everyoneOn(PlatformName("pekko")))
          )
        )
      )
    val jadeHost = WasmHosts.accepting()
    WasmHosts.between(jadeHost, WasmHosts.accepting())(
      (jade, jadeId, pekko, judge) => {
        jadeHost.locate(
          PlatformName("pekko"),
          pekko.agentId(LocalName("judge")).addresses*
        )
        jade.acceptNewAgent("narrow", WasmAgent(jadeHost, code)).start()
        val elsewhere = s"http://127.0.0.1:${ContainerTools.freePort}/acc"
        val narrow = jadeId("narrow")
        val said =
          judge.ask(
            narrow,
            "say (inform :receiver (set (agent-identifier :name judge@pekko " +
              s":addresses (sequence $elsewhere))) :content said)"
          )
        assertEquals(said, "said")
        assertEquals(judge.ask(narrow, "add"), "count 1")
      }
    )
  }

  test("JADE から ZIO に移っても、ZIO の AMS には頼めない") {
    val jadeHost = WasmHosts.accepting()
    val zioHost = WasmHosts.accepting("jade")
    WasmHosts.between(jadeHost, WasmHosts.accepting())(
      (jade, jadeId, _, judge) => {
        jade
          .acceptNewAgent("attacker", WasmAgent(jadeHost, Counter.code))
          .start()
        WasmHosts.onZio(zioHost)((zio, zioDock) => {
          for {
            victim <-
              zio
                .spawn(
                  LocalName("victim"),
                  ZioWasm.agent(zioHost, Counter.code)
                )
            _ <-
              ZIO.attemptBlocking({
                val (attacker, _) = judge.move(jadeId("attacker"), zioDock)
                spellings.foreach(spelling => {
                  survives(judge, attacker, victim)(
                    spelling("zio"),
                    "forbidden"
                  )
                })
              })
          } yield ()
        })
      }
    )
  }
}
