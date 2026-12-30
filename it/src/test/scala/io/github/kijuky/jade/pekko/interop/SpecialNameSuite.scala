package io.github.kijuky.jade.pekko.interop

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
import io.github.kijuky.jade.pekko.cluster.JadeTools
import io.github.kijuky.jade.scaladsl.*
import io.github.kijuky.jade.scaladsl.Performative as JadePerformative
import jade.core.AID
import jade.lang.acl.ACLMessage
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.util.logging.Level
import java.util.logging.Logger
import scala.concurrent.Await
import scala.concurrent.Promise
import scala.concurrent.duration.*
import scala.util.Using

/** 日本語や、XML の記号を含む名前のエージェントが、HTTP でオリジナルの JADE と往復します。JADE の側では、文字コードを指定しません。 */
class SpecialNameSuite extends munit.FunSuite {
  private val jadeAddress = s"http://127.0.0.1:${ContainerTools.freePort}/acc"
  private lazy val jade = JadeTools.httpMain("jade", jadeAddress)

  private def start(name: String, definition: ScalaAgent): Unit =
    jade.acceptNewAgent(name, JadeAgent(definition)).start()

  private def senderAndContent(message: ACLMessage): (String, String) =
    (message.getSender.getName, message.getContent)

  private def withPekko(body: PekkoPlatform => Unit): Unit =
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.start(PlatformName("pekko"), port = Port.Any)
      )
    )(body)

  override def beforeAll(): Unit = {
    // JADE は起動と終了をログに出すので、テストの間は止めます
    Logger.getLogger("").setLevel(Level.OFF)
  }

  override def afterAll(): Unit = {
    jade.getPlatformController.kill()
  }

  // 依頼人と窓口の名前です
  private val names = Seq(("依頼人", "窓口"), ("R&D<1>", "Q&A"))

  names.foreach((client, desk) => {
    test(s"JADE の $client が、Pekko の $desk に尋ねて、答えを受け取る") {
      withPekko(pekko => {
        val answering =
          PekkoAgent(context => {
            Behaviors.receiveMessage[AclMessage](message => {
              val from = message.sender.fold("")(_.name)
              context.send(message.reply(Performative.Inform, s"$from さん"))
              Behaviors.same
            })
          })
        val deskId =
          ContainerTools.await(pekko.spawn(LocalName(desk), answering))
        val got = Promise[Option[(String, String)]]()
        start(
          client,
          ScalaAgent {
            oneShot {
              val remote = AID(deskId.name, AID.ISGUID)
              deskId.addresses.foreach(remote.addAddresses)
              ask(
                Message(JadePerformative.Request, Seq(remote), "hello"),
                10.seconds
              )(reply => {
                got.success(
                  reply.map(senderAndContent)
                )
              })
            }
          }
        )
        assertEquals(
          Await.result(got.future, 30.seconds),
          Some((s"$desk@pekko", s"$client@jade さん"))
        )
      })
    }

    test(s"Pekko の $client が、JADE の $desk に尋ねて、答えを受け取る") {
      start(
        desk,
        ScalaAgent {
          answer { case message @ JadePerformative.Request(_) =>
            val from = message.getSender.getName
            message.reply(JadePerformative.Inform, s"$from さん")
          }
        }
      )
      withPekko(pekko => {
        val got = Promise[(Option[String], String)]()
        val to =
          AgentId(s"$desk@jade", Seq(TransportAddress(jadeAddress)))
        val asker =
          PekkoAgent(context => {
            context.send(AclMessage(Performative.Request, Seq(to), "hello"))
            Behaviors.receiveMessage[AclMessage](message => {
              got.success((message.sender.map(_.name), message.content))
              Behaviors.stopped
            })
          })
        ContainerTools.await(pekko.spawn(LocalName(client), asker))
        assertEquals(
          Await.result(got.future, 30.seconds),
          (Some(s"$desk@jade"), s"$client@pekko さん")
        )
      })
    }
  })
}
