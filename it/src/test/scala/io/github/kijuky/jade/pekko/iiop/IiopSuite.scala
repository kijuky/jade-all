package io.github.kijuky.jade.pekko.iiop

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeCorba
import io.github.kijuky.jade.pekko.interop.JadeOutput
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.pekko.interop.agents.JadeForeignAsker
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.concurrent.duration.*
import scala.concurrent.duration.Duration
import scala.util.Using

/** オリジナルの JADE の IIOP の MTP と、IIOP でメッセージを往復させます。 */
class IiopSuite extends JadeOutput {

  override val munitTimeout: Duration = 90.seconds

  test("IIOP で、JADE のエージェントに尋ねて答えを受け取る") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.start(PlatformName("orb"), port = Port.Any)
      )
    )(pekko => {
      val ior =
        ContainerTools.await(
          pekko.install(Iiop.at(Endpoint.loopback(Port.Any)))
        )
      Using.resource(JadeCorba.start())(corba => {
        val got = LinkedBlockingQueue[String]()
        // 返事は IIOP で受けたいので、返事の宛先のアドレスを IOR だけにします
        val asker =
          PekkoAgent(context => {
            context.send(
              AclMessage(
                Performative.Request,
                Seq(
                  AgentId(
                    "answerer@corba",
                    Seq(TransportAddress(corba.address))
                  )
                ),
                "hello"
              ).copy(replyTo =
                Seq(AgentId("asker@orb", Seq(ior)))
              )
            )
            Behaviors.receiveMessage[AclMessage](message => {
              got.put(message.content)
              Behaviors.same
            })
          })
        ContainerTools.await(pekko.spawn(LocalName("asker"), asker))

        assertEquals(got.poll(30, TimeUnit.SECONDS), "jade:hello")
      })
    })
  }

  test("こちらのメインに参加した JADE のコンテナーから、IIOP の宛先に送れる") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("net"), port = Port.Any)
      )
    )(main => {
      ContainerTools.await(main.install(Iiop.at(Endpoint.loopback(Port.Any))))
      Using.resource(JadeCorba.start())(corba => {
        val got = LinkedBlockingQueue[String]()
        val judge =
          PekkoAgent(_ => {
            Behaviors.receiveMessage[AclMessage](message => {
              got.put(message.content)
              Behaviors.same
            })
          })
        ContainerTools.await(main.spawn(LocalName("judge"), judge))
        val asker = classOf[JadeForeignAsker].getName
        val container =
          JadeProcesses.startJadeContainer(
            ContainerTools.joinPort(main),
            s"asker:$asker(answerer@corba,${corba.address})"
          )
        Using.resource(JadeProcesses.jadeResource(container))(_ => {
          assertEquals(got.poll(30, TimeUnit.SECONDS), "jade:hello")
        })
      })
    })
  }
}
