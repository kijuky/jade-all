package io.github.kijuky.jade.pekko.cluster

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.EchoProvider
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeEchoAgent
import io.github.kijuky.jade.pekko.interop.JadeOutput
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.pekko.interop.JadeReporterAgent
import io.github.kijuky.jade.pekko.interop.JadeSearcherAgent
import io.github.kijuky.jade.pekko.interop.agents.JadeAdminAgent
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import scala.concurrent.Await
import scala.concurrent.Promise
import scala.concurrent.duration.*
import scala.concurrent.duration.Duration
import scala.util.Using

/** オリジナルの JADE と、同じプラットフォームのコンテナーになって通信します。 */
class ContainerSuite extends JadeOutput {
  override val munitTimeout: Duration = 90.seconds

  // JADE の停止は非同期なので、同じ JVM では、メインを 1 回だけ作ります
  test("JADE のメインコンテナーに参加して、尋ねて答え、AMS から操作できる") {
    val mainPort = ContainerTools.freePort
    val main = JadeTools.echoMain(mainPort)
    Using.resource(
      ContainerTools.await(PekkoPlatform.join(Endpoint.loopback(mainPort)))
    )(pekko => {
      assertEquals(pekko.name, "net")
      ContainerTools.await(
        pekko.spawn(LocalName("pekko-echo"), ContainerTools.echo)
      )
      assertEquals(ContainerTools.pekkoSearches(pekko), Seq("jade-echo"))

      assertEquals(
        JadeTools.jadeAsks(main, "asker1", "pekko-echo"),
        Some("pekko:こんにちは")
      )
      assertEquals(
        ContainerTools.pekkoAsks(pekko, "asker2", "jade-echo"),
        "jade:こんにちは"
      )

      val report = Promise[String]()
      val admin =
        JadeAdminAgent(
          pekko.containerName.getOrElse(fail("no container name")),
          "pekko-echo",
          classOf[EchoProvider],
          report
        )
      main.acceptNewAgent("admin", admin).start()
      assertEquals(
        Await.result(report.future, 60.seconds),
        Seq(
          "suspended=true,pekko:hi",
          "created=INFORM,made:hi,FAILURE",
          "killed=INFORM,true",
          "exited=INFORM,true"
        ).mkString(" ")
      )
    })
    main.getPlatformController.kill()
  }

  test("メインコンテナーを作り、JADE のコンテナーが参加する") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("net"), port = Port.Any)
      )
    )(pekko => {
      val mainPort = ContainerTools.joinPort(pekko)
      ContainerTools.await(
        pekko.spawn(LocalName("pekko-echo"), ContainerTools.echo)
      )
      val got = Promise[String]()
      val searched = Promise[String]()
      // 1 通目は reporter の報告、2 通目は searcher の検索の結果です
      ContainerTools.await(
        pekko.spawn(
          LocalName("judge"),
          PekkoAgent(_ => {
            Behaviors.receiveMessage[AclMessage](message => {
              if (!got.trySuccess(message.content))
                searched.success(message.content)
              Behaviors.same
            })
          })
        )
      )
      val reporter = classOf[JadeReporterAgent].getName
      val jade =
        JadeProcesses.startJadeContainer(
          mainPort,
          s"jade-echo:${classOf[JadeEchoAgent].getName};" +
            s"reporter:$reporter(pekko-echo)"
        )
      Using.resource(JadeProcesses.jadeResource(jade))(_ => {
        assertEquals(Await.result(got.future, 30.seconds), "pekko:こんにちは")
        // 別のプラットフォームから JADE のコンテナーに尋ね、返事が外へ出ることを確かめます
        Using.resource(
          ContainerTools.await(
            PekkoPlatform.start(PlatformName("far"), port = Port.Any)
          )
        )(far => {
          val outside = AgentId("jade-echo@net", Seq(pekko.address))
          assertEquals(farAsks(far, outside), "jade:hello")
        })
        assertEquals(
          ContainerTools.pekkoAsks(pekko, "asker", "jade-echo"),
          "jade:こんにちは"
        )
        // reporter の後で、DF を探すエージェントを足します
        val later =
          JadeProcesses.startJadeContainer(
            mainPort,
            s"searcher:${classOf[JadeSearcherAgent].getName}"
          )
        Using.resource(JadeProcesses.jadeResource(later))(_ => {
          assertEquals(Await.result(searched.future, 30.seconds), "jade-echo")
        })
      })
    })
  }

  private def farAsks(far: PekkoPlatform, to: AgentId): String = {
    val got = Promise[String]()
    val asking =
      PekkoAgent(context => {
        context.send(
          AclMessage(
            performative = Performative.Request,
            receivers = Seq(to),
            content = "hello"
          )
        )
        Behaviors.receiveMessage[AclMessage](message => {
          got.success(message.content)
          Behaviors.stopped
        })
      })
    ContainerTools.await(far.spawn(LocalName("asking"), asking))
    Await.result(got.future, 30.seconds)
  }
}
