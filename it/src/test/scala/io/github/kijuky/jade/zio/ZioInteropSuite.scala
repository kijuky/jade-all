package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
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
import io.github.kijuky.jade.pekko.security.TestCertificates
import io.github.kijuky.jade.scaladsl.*
import io.github.kijuky.jade.scaladsl.Performative as JadePerformative
import jade.core.AID
import jade.wrapper.AgentContainer
import org.apache.pekko.actor.typed.scaladsl.Behaviors
import zio.Duration
import zio.Promise
import zio.ZIO

import java.util.logging.Level
import java.util.logging.Logger
import scala.concurrent.Promise as FuturePromise
import scala.concurrent.duration.*

/** ZIO のプラットフォームが、HTTP の MTP で、ほかの ZIO、Pekko、オリジナルの JADE と往復します。 */
class ZioInteropSuite extends munit.FunSuite {
  private val within = Duration.fromSeconds(10)
  private val anyPort = Endpoint.loopback(Port.Any)

  private def zioAsks(platform: ZioPlatform, to: AgentId, content: String) =
    for {
      got <- Promise.make[Nothing, Option[AclMessage]]
      asker =
        ZioAgent(context => {
          context
            .ask(AclMessage(Performative.Request, Seq(to), content), within)
            .flatMap(got.succeed)
        })
      _ <- platform.spawn(LocalName("asker"), asker)
      reply <- got.await
    } yield reply.map(message => (message.performative, message.content))

  test("ZIO のプラットフォーム同士が、HTTP で尋ねて答える") {
    val reply =
      ZioTesting.run(for {
        a <- ZioPlatform.start(PlatformName("a"), anyPort)
        b <- ZioPlatform.start(PlatformName("b"), anyPort)
        echo <- b.spawn(LocalName("echo"), ZioTesting.echo("b"))
        reply <- zioAsks(a, echo, "こんにちは")
      } yield reply)
    assertEquals(reply, Some((Performative.Inform, "b:こんにちは")))
  }

  test("HTTPS で待ち受け、相手の証明書を確かめて尋ねて答える") {
    val tls = TestCertificates.context(TestCertificates.keyStore)
    val security = Security(Some(tls), None, true)
    val reply =
      ZioTesting.run(for {
        a <- ZioPlatform.start(PlatformName("a"), anyPort, security)
        b <- ZioPlatform.start(PlatformName("b"), anyPort, security)
        echo <- b.spawn(LocalName("echo"), ZioTesting.echo("b"))
        reply <- zioAsks(a, echo, "hello")
      } yield (echo.addresses.map(_.takeWhile(_ != ':')), reply))
    assertEquals(
      reply,
      (Seq("https"), Some((Performative.Inform, "b:hello")))
    )
  }

  test("ほかのプラットフォームの居ない宛先には、そのプラットフォームの AMS が FAILURE を返す") {
    val reply =
      ZioTesting.run(for {
        a <- ZioPlatform.start(PlatformName("a"), anyPort)
        b <- ZioPlatform.start(PlatformName("b"), anyPort)
        reply <- zioAsks(a, b.agentId(LocalName("nobody")), "x")
      } yield reply.map((performative, _) => performative))
    assertEquals(reply, Some(Performative.Failure))
  }

  test("Pekko と ZIO のエージェントが、両方向で尋ねて答える") {
    val pekkoEcho =
      PekkoAgent(context => {
        Behaviors.receiveMessage[AclMessage](message => {
          context.send(
            message.reply(Performative.Inform, s"pekko:${message.content}")
          )
          Behaviors.same
        })
      })
    val replies =
      ZioTesting.run(for {
        pekko <- ZIO.fromAutoCloseable(ZIO.fromFuture(_ => startPekko))
        zio <- ZioPlatform.start(PlatformName("zio"), anyPort)
        echo <- ZIO.fromFuture(_ => pekko.spawn(LocalName("echo"), pekkoEcho))
        toPekko <- zioAsks(zio, echo, "hello")
        zioEcho <- zio.spawn(LocalName("echo"), ZioTesting.echo("zio"))
        toZio <- ZIO.fromFuture(_ => pekkoAsks(pekko, zioEcho))
      } yield (toPekko, toZio))
    assertEquals(
      replies,
      (Some((Performative.Inform, "pekko:hello")), "zio:hello")
    )
  }

  private def startPekko =
    PekkoPlatform.start(PlatformName("pekko"), port = Port.Any)

  private def pekkoAsks(pekko: PekkoPlatform, to: AgentId) = {
    val got = FuturePromise[String]()
    val asker =
      PekkoAgent(context => {
        context.send(AclMessage(Performative.Request, Seq(to), "hello"))
        Behaviors.receiveMessage[AclMessage](message => {
          got.success(message.content)
          Behaviors.stopped
        })
      })
    pekko.spawn(LocalName("asker"), asker)
    got.future
  }

  test("JADE と ZIO のエージェントが、両方向で尋ねて答える") {
    // JADE は起動と終了をログに出すので、テストの間は止めます
    Logger.getLogger("").setLevel(Level.OFF)
    val jadeAddress = s"http://127.0.0.1:${ContainerTools.freePort}/acc"
    val replies =
      ZioTesting.run(for {
        zio <- ZioPlatform.start(PlatformName("zio"), anyPort)
        container <-
          ZIO.acquireRelease(
            ZIO.attemptBlocking(JadeTools.httpMain("jade", jadeAddress))
          )(container => {
            ZIO.attemptBlocking(container.getPlatformController.kill()).ignore
          })
        _ <-
          ZIO.attemptBlocking(
            container.acceptNewAgent(
              "answerer",
              JadeAgent(JadeTools.jadeEcho)
            ).start()
          )
        answerer = AgentId("answerer@jade", Seq(TransportAddress(jadeAddress)))
        toJade <- zioAsks(zio, answerer, "hello")
        echo <- zio.spawn(LocalName("echo"), ZioTesting.echo("zio"))
        toZio <- ZIO.fromFuture(_ => jadeAsks(container, echo))
      } yield (toJade, toZio))
    assertEquals(
      replies,
      (Some((Performative.Inform, "jade:hello")), Some("zio:こんにちは \"JADE\""))
    )
  }

  private def jadeAsks(container: AgentContainer, to: AgentId) = {
    val got = FuturePromise[Option[String]]()
    val asker =
      ScalaAgent {
        oneShot {
          val remote = AID(to.name, AID.ISGUID)
          to.addresses.foreach(remote.addAddresses)
          val request =
            Message(JadePerformative.Request, Seq(remote), "こんにちは \"JADE\"")
          ask(JadeTools.utf8(request), 10.seconds)(reply => {
            got.success(reply.flatMap(_.content))
          })
        }
      }
    container.acceptNewAgent("asker", JadeAgent(asker)).start()
    got.future
  }
}
