package io.github.kijuky.jade.pekko.jicp.frontend

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.Topic
import io.github.kijuky.jade.pekko.FrontEnds
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.cluster.CuttableRelay
import io.github.kijuky.jade.pekko.interop.JadeEchoAgent
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.pekko.interop.agents.JadeTopicAgent
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.annotation.tailrec
import scala.util.Using

/** JADE の分割コンテナーの FrontEnd を、実際の `jade.MicroBoot` で確かめます。 */
class SplitContainerSuite extends FrontEndTools {

  test("FrontEnd のエージェントが、プラットフォームのエージェントとして話せる") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("net"), port = Port.Any)
      )
    )(main => {
      val got = LinkedBlockingQueue[String]()
      val asker =
        PekkoAgent(context => {
          Behaviors.receiveMessage[AclMessage](message => {
            if (message.content == "go") {
              val to = main.agentId(LocalName("jade-echo"))
              context.send(AclMessage(Performative.Request, Seq(to), "hello"))
            } else got.put(message.content)
            Behaviors.same
          })
        })
      ContainerTools.await(main.spawn(LocalName("asker"), asker))
      val starter =
        PekkoAgent(context => {
          val to = main.agentId(LocalName("asker"))
          context.send(AclMessage(Performative.Inform, Seq(to), "go"))
          Behaviors.empty
        })
      val serving =
        FrontEnds.serve(
          Endpoint.loopback(ContainerTools.joinPort(main)),
          Endpoint.loopback(Port.Any)
        )
      Using.resource(ContainerTools.await(serving))(frontEnds => {
        val front =
          microBoot(
            frontEnds.port,
            Seq(
              "-max-disconnection-time",
              "10000",
              "-agents",
              s"jade-echo:${classOf[JadeEchoAgent].getName}"
            )
          )
        Using.resource(JadeProcesses.jadeResource(front))(_ => {
          @tailrec
          def ask(tries: Int): String = {
            ContainerTools.await(
              main.spawn(LocalName(s"starter$tries"), starter)
            )
            Option(got.poll(2, TimeUnit.SECONDS))
              .filter(_ == "jade:hello") match {
              case Some(found) => found
              case None        =>
                assert(tries > 0, "no answer")
                TimeUnit.SECONDS.sleep(1)
                ask(tries - 1)
            }
          }
          assertEquals(ask(20), "jade:hello")

          // FrontEnd が終わると、代わりのエージェントも居なくなって、届けられないと返ります
          front.destroyForcibly().waitFor()
          @tailrec
          def lost(tries: Int): Boolean = {
            ContainerTools.await(main.spawn(LocalName(s"again$tries"), starter))
            val answer = Option(got.poll(2, TimeUnit.SECONDS))
            answer.exists(_.contains("not found")) || {
              assert(tries > 0, s"still answering: $answer")
              TimeUnit.SECONDS.sleep(1)
              lost(tries - 1)
            }
          }
          assert(lost(20))
        })
      })
    })
  }

  test("FrontEnd のトピックの登録と、AMS の create-agent と、切れた接続の再開") {
    withFrontEnds(Security.none)((main, got, frontEnds) => {
      Using.resource(CuttableRelay(frontEnds.port))(relay => {
        val listener = classOf[JadeTopicAgent].getName
        val front =
          microBoot(
            relay.port,
            Seq(
              "-services",
              "jade.core.messaging.TopicManagementFEService",
              "-agents",
              s"topic:$listener"
            )
          )
        Using.resource(JadeProcesses.jadeResource(front))(_ => {
          def next(): String = String.valueOf(got.poll(30, TimeUnit.SECONDS))
          assertEquals(next(), "topic:ready")
          val news = Topic("news.a")
          send(
            main,
            "publisher",
            AclMessage(Performative.Inform, Seq(news), "first")
          )
          assertEquals(next(), "topic:first")

          relay.cut()
          TimeUnit.SECONDS.sleep(3)
          send(
            main,
            "again",
            AclMessage(Performative.Inform, Seq(news), "second")
          )
          assertEquals(next(), "topic:second")

          // FrontEnd のコンテナーに作ったエージェントも、トピックに登録して通知してきます
          val create =
            "((action (agent-identifier :name ams@net) (create-agent " +
              s":agent-name added :class-name $listener " +
              ":container (container-ID :name Container-1))))"
          send(
            main,
            "admin",
            AclMessage(
              Performative.Request,
              Seq(main.agentId(LocalName("ams"))),
              create
            )
              .copy(
                language = "fipa-sl",
                ontology = "JADE-Agent-Management",
                protocol = "fipa-request"
              )
          )
          assertEquals(next(), "added:ready")
        })
      })
    })
  }
}
