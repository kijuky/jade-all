package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.util.Using

/** JADE で使える名前は、actor の名前に使えない文字があっても使えます。 */
class AgentNameSuite extends munit.FunSuite {
  private val names =
    Seq("受付 1", "a/b", "$first", ".", "..", "100%", "a+b").map(LocalName.apply)

  test("actor の名前に使えない名前のエージェントと、メッセージを往復させる") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.start(PlatformName("names"), port = Port.Any)
      )
    )(platform => {
      names.foreach(name => {
        ContainerTools.await(platform.spawn(name, ContainerTools.echo))
      })
      val answers = LinkedBlockingQueue[String]()
      val asker =
        PekkoAgent(context => {
          names.foreach(name => {
            val to = platform.agentId(name)
            context.send(AclMessage(Performative.Request, Seq(to), name))
          })
          Behaviors.receiveMessage[AclMessage](message => {
            answers.put(message.content)
            Behaviors.same
          })
        })
      ContainerTools.await(platform.spawn(LocalName("asker"), asker))

      val got =
        names.map(_ => String.valueOf(answers.poll(10, TimeUnit.SECONDS)))

      assertEquals(got.sorted, names.map(name => s"pekko:$name").sorted)
      val running = ContainerTools.await(platform.agentNames)
      assert(names.forall(running.contains), running)
    })
  }

  test("空の名前は失敗し、他のエージェントは動き続ける") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.start(PlatformName("names"), port = Port.Any)
      )
    )(platform => {
      intercept[IllegalArgumentException](
        ContainerTools.await(
          platform.spawn(LocalName(""), ContainerTools.echo)
        )
      )
      // :agent-name の無い create-agent です
      val className = classOf[EchoProvider].getName
      assertEquals(
        CreateAgentRequest(platform, s""":class-name "$className""""),
        Some(Performative.Failure)
      )
      ContainerTools.await(
        platform.spawn(LocalName("after"), ContainerTools.echo)
      )
    })
  }
}
