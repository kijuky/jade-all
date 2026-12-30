package io.github.kijuky.jade.pekko.security

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools

import java.util.concurrent.LinkedBlockingQueue
import scala.util.Using

/** 権限を確かめるプラットフォームに、ほかのプラットフォームから依頼します。 */
class OutsiderSuite extends SecuredPlatform {

  private def outside: PekkoPlatform =
    ContainerTools.await(
      PekkoPlatform.start(PlatformName("outside"), Port.Any)
    )

  test("ほかのプラットフォームからは、監視も MTP の追加もできない") {
    Using.resource(secured)(main => {
      Using.resource(outside)(other => {
        val replies = LinkedBlockingQueue[AclMessage]()
        val spy = other.agentId(LocalName("spy"))
        val tool =
          s"(agent-identifier :name ${spy.name} " +
            s":addresses (sequence ${other.address}))"
        def act(body: String) =
          request(
            main,
            s"((action (agent-identifier :name ams@net) $body))"
          )
        val asks =
          Seq(
            act(
              s"(sniff-on :sniffer $tool :sniffed-agents " +
                "(set (agent-identifier :name victim@net)))"
            ),
            act(
              "(install-mtp :address http://localhost:1/acc " +
                ":container (container-ID :name Main-Container))"
            ),
            act("(shutdown-platform)")
          )
        val subscribe =
          request(main, "").copy(
            performative = Performative.Subscribe,
            ontology = "JADE-Introspection"
          )
        ContainerTools.await(
          other.spawn(LocalName("spy"), sender(asks :+ subscribe, replies))
        )
        val answers = Seq.fill(4)(next(replies))
        assertEquals(
          answers.count(_.content.contains("unauthorised")),
          3,
          answers.map(_.content).mkString("\n")
        )
        assertEquals(answers.count(_.performative == Performative.Refuse), 1)
      })
    })
  }

  test("別のプラットフォーム宛てのものは、同じ名前のエージェントに配らない") {
    Using.resource(secured)(main => {
      Using.resource(outside)(other => {
        val got = LinkedBlockingQueue[AclMessage]()
        ContainerTools.await(main.spawn(LocalName("victim"), recorder(got)))
        val elsewhere = AgentId("victim@elsewhere", Seq(main.address))
        val here = main.agentId(LocalName("victim"))
        val messages =
          Seq(elsewhere -> "elsewhere", here -> "here").map((to, content) => {
            AclMessage(Performative.Inform, Seq(to), content)
          })
        ContainerTools.await(
          other.spawn(
            LocalName("sender"),
            sender(messages, LinkedBlockingQueue())
          )
        )
        assertEquals(next(got).content, "here")
      })
    })
  }
}
