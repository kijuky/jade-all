package io.github.kijuky.jade.pekko.cluster

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.EchoProvider
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import scala.concurrent.Promise
import scala.util.Using

/** create-agent で作った Pekko のエージェントを、AMS への依頼で移して増やします。 */
class RelocationSuite extends munit.FunSuite {

  private def ask(
      platform: PekkoPlatform,
      asker: String,
      message: AclMessage
  ): String = {
    val got = Promise[String]()
    val definition =
      PekkoAgent(context => {
        context.send(message)
        Behaviors.receiveMessage[AclMessage](reply => {
          got.success(s"${reply.performative} ${reply.content}")
          Behaviors.stopped
        })
      })
    ContainerTools.await(platform.spawn(LocalName(asker), definition))
    ContainerTools.await(got.future)
  }

  private def manage(
      platform: PekkoPlatform,
      asker: String,
      ontology: String,
      operation: String
  ): String = {
    val ams = platform.agentId(LocalName("ams"))
    val content =
      s"((action (agent-identifier :name ${ams.name}) ($operation)))"
    ask(
      platform,
      asker,
      AclMessage(Performative.Request, Seq(ams), content)
        .copy(language = "fipa-sl", ontology = ontology)
    )
  }

  private def relocate(
      platform: PekkoPlatform,
      asker: String,
      operation: String,
      to: String,
      more: String
  ): String = {
    val description =
      s"(mobile-agent-description :name (agent-identifier :name made@net) :destination (location :name $to))"
    manage(
      platform,
      asker,
      "jade-mobility-ontology",
      s"$operation :mobile-agent-description $description$more"
    ).takeWhile(_ != ' ')
  }

  // 返事の内容と、そのエージェントが居るコンテナーです
  private def state(
      platform: PekkoPlatform,
      asker: String,
      name: String
  ): String = {
    val greeting =
      ask(
        platform,
        s"$asker-greeting",
        AclMessage(
          Performative.Request,
          Seq(platform.agentId(LocalName(name))),
          "hi"
        )
      )
    val where =
      manage(
        platform,
        s"$asker-where",
        "JADE-Agent-Management",
        s"where-is-agent :agent-identifier (agent-identifier :name $name@net)"
      )
    val container =
      Seq(ContainerName.Main, "Container-1").find(where.contains)
    s"$greeting at ${container.getOrElse("nowhere")}"
  }

  test("作ったエージェントは、移すと移し先で作り直され、増やすと 2 つになる") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("net"), port = Port.Any)
      )
    )(main => {
      val port = ContainerTools.joinPort(main)
      Using.resource(
        ContainerTools.await(PekkoPlatform.join(Endpoint.loopback(port)))
      )(_ => {
        val provider = classOf[EchoProvider].getName
        manage(
          main,
          "create",
          "JADE-Agent-Management",
          s"""create-agent :agent-name made :class-name "$provider" :arguments (sequence made)"""
        )
        assertEquals(
          state(main, "first", "made"),
          "Inform made:hi at Main-Container"
        )

        assertEquals(
          relocate(main, "move", "move-agent", "Container-1", ""),
          "Inform"
        )
        assertEquals(
          state(main, "moved", "made"),
          "Inform made:hi at Container-1"
        )

        assertEquals(
          relocate(
            main,
            "clone",
            "clone-agent",
            ContainerName.Main,
            " :new-name copy"
          ),
          "Inform"
        )
        assertEquals(
          state(main, "cloned", "copy"),
          "Inform made:hi at Main-Container"
        )
        assertEquals(
          state(main, "kept", "made"),
          "Inform made:hi at Container-1"
        )

        assertEquals(
          relocate(main, "lost", "move-agent", "Container-9", ""),
          "Failure"
        )
        assertEquals(
          state(main, "stayed", "made"),
          "Inform made:hi at Container-1"
        )
      })
    })
  }
}
