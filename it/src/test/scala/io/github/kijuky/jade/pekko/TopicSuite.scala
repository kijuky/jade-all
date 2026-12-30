package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.Topic
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeOutput
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.pekko.interop.agents.JadeTopicAgent
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.concurrent.ExecutionContext.Implicits.*
import scala.util.Using

/** トピックへの配信が、オリジナルの JADE のコンテナーとの間で届くことを確かめます。 */
class TopicSuite extends JadeOutput {

  private val services = "jade.core.messaging.TopicManagementService"

  private final class Judge {
    private val got = LinkedBlockingQueue[String]()

    val agent: PekkoAgent =
      PekkoAgent(_ => {
        Behaviors.receiveMessage[AclMessage](message => {
          got.put(message.content)
          Behaviors.same
        })
      })

    /** 次の `count` 件を、並べ替えて返します。 */
    def next(count: Int): String =
      Seq
        .fill(count)(got.poll(30, TimeUnit.SECONDS))
        .map(String.valueOf)
        .sorted
        .mkString(" ")
  }

  // 登録し、受け取った内容を judge に通知します。leave を受け取ると、登録を外します
  private def subscriber(judge: AgentId, topic: AgentId): PekkoAgent =
    PekkoAgent(context => {
      def tell(what: String): Unit = {
        val content = s"${context.id.localName}:$what"
        context.send(AclMessage(Performative.Inform, Seq(judge), content))
      }
      context.register(topic).foreach(_ => tell("ready"))
      Behaviors.receiveMessage[AclMessage](message => {
        if (message.content == "leave") {
          context.deregister(topic).foreach(_ => tell("left"))
        } else tell(message.content)
        Behaviors.same
      })
    })

  private def send(
      platform: PekkoPlatform,
      sender: String,
      to: AgentId,
      content: String
  ): Unit = {
    val definition =
      PekkoAgent(context => {
        context.send(AclMessage(Performative.Inform, Seq(to), content))
        Behaviors.stopped
      })
    ContainerTools.await(platform.spawn(LocalName(sender), definition))
    ()
  }

  test("Pekko がメインのとき、トピックに送ると、登録したエージェントに届く") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("net"), port = Port.Any)
      )
    )(main => {
      val judge = Judge()
      ContainerTools.await(main.spawn(LocalName("judge"), judge.agent))
      val to = main.agentId(LocalName("judge"))
      ContainerTools.await(
        main.spawn(LocalName("early"), subscriber(to, Topic("news")))
      )
      assertEquals(judge.next(1), "early:ready")

      val port = ContainerTools.joinPort(main)
      Using.resource(JadeProcesses.jadeResource(listener(port)))(_ => {
        assertEquals(judge.next(1), "listener:ready")
        val listener = main.agentId(LocalName("listener"))

        // 後から参加した JADE のコンテナーにも、先の登録が伝わっています
        send(main, "a", listener, "publish news one")
        assertEquals(judge.next(2), "early:one listener:one")

        Using.resource(
          ContainerTools.await(PekkoPlatform.join(Endpoint.loopback(port)))
        )(far => {
          ContainerTools.await(
            far.spawn(LocalName("late"), subscriber(to, Topic("news.today")))
          )
          assertEquals(judge.next(1), "late:ready")

          send(main, "b", Topic("news.today"), "two")
          assertEquals(judge.next(2), "late:two listener:two")
          send(far, "c", Topic("news"), "three")
          assertEquals(judge.next(2), "early:three listener:three")
          send(main, "d", listener, "publish news.today four")
          assertEquals(judge.next(2), "late:four listener:four")

          send(main, "e", main.agentId(LocalName("early")), "leave")
          assertEquals(judge.next(1), "early:left")
          send(main, "f", listener, "publish news five")
          assertEquals(judge.next(1), "listener:five")
        })
      })
    })
  }

  private def listener(port: Port): Process =
    JadeProcesses.boot(
      Seq(
        "-container",
        "-host",
        "127.0.0.1",
        "-port",
        port.toString,
        "-local-host",
        "127.0.0.1",
        "-local-port",
        ContainerTools.freePort.toString,
        "-services",
        services,
        "-agents",
        s"listener:${classOf[JadeTopicAgent].getName}"
      )
    )

  test("JADE がメインのとき、参加した Pekko のエージェントもトピックで受け取る") {
    val port = ContainerTools.freePort
    val main =
      JadeProcesses.boot(
        Seq(
          "-host",
          "127.0.0.1",
          "-port",
          port.toString,
          "-local-host",
          "127.0.0.1",
          "-local-port",
          port.toString,
          "-platform-id",
          "topics",
          "-services",
          services
        )
      )
    Using.resource(JadeProcesses.jadeResource(main))(_ => {
      val judge = Judge()
      val joined =
        ContainerTools.joinWhenReady(port, Security.none, "judge", judge.agent)
      Using.resource(joined)(member => {
        val to = member.agentId(LocalName("judge"))
        ContainerTools.await(
          member.spawn(LocalName("late"), subscriber(to, Topic("news.today")))
        )
        assertEquals(judge.next(1), "late:ready")

        Using.resource(JadeProcesses.jadeResource(listener(port)))(_ => {
          assertEquals(judge.next(1), "listener:ready")
          val jade = member.agentId(LocalName("listener"))
          send(member, "a", jade, "publish news.today one")
          assertEquals(judge.next(2), "late:one listener:one")
          send(member, "b", Topic("news.today"), "two")
          assertEquals(judge.next(2), "late:two listener:two")
        })
      })
    })
  }
}
