package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.Topic
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.agents.JadeTopicAgent
import io.github.kijuky.jade.pekko.jicp.frontend.FrontEndTools
import zio.Duration
import zio.ZIO

import java.util.concurrent.TimeUnit

/** ZIO のエンドポイントで、実際の `jade.MicroBoot` の FrontEnd を受け、メインコンテナーに参加させます。 */
class ZioSplitContainerSuite extends FrontEndTools {

  test("FrontEnd のエージェントが、トピックに登録して受け取り、AMS の create-agent で増える") {
    withJudge((main, got) => {
      def next(): String = String.valueOf(got.poll(30, TimeUnit.SECONDS))
      val listener = classOf[JadeTopicAgent].getName
      val heard =
        ZioTesting.run(Duration.fromSeconds(80))(for {
          fronts <-
            ZioFrontEnds.serve(
              Endpoint.loopback(ContainerTools.joinPort(main)),
              Endpoint.loopback(Port.Any)
            )
          options =
            Seq(
              "-services",
              "jade.core.messaging.TopicManagementFEService",
              "-agents",
              s"topic:$listener"
            )
          _ <-
            ZIO.acquireRelease(ZIO.succeed(microBoot(fronts.port, options)))(
              front => ZIO.succeed(front.destroyForcibly().waitFor())
            )
          ready <- ZIO.attemptBlocking(next())
          news = AclMessage(Performative.Inform, Seq(Topic("news.a")), "first")
          _ <- ZIO.attemptBlocking(send(main, "publisher", news))
          first <- ZIO.attemptBlocking(next())
          _ <- ZIO.attemptBlocking(send(main, "admin", create(main, listener)))
          added <- ZIO.attemptBlocking(next())
        } yield Seq(ready, first, added))
      assertEquals(heard, Seq("topic:ready", "topic:first", "added:ready"))
    })
  }

  private def create(main: PekkoPlatform, listener: String) =
    AclMessage(
      Performative.Request,
      Seq(main.agentId(LocalName("ams"))),
      "((action (agent-identifier :name ams@net) (create-agent " +
        s":agent-name added :class-name $listener " +
        ":container (container-ID :name Container-1))))"
    ).copy(
      language = "fipa-sl",
      ontology = "JADE-Agent-Management",
      protocol = "fipa-request"
    )
}
