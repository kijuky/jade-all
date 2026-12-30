package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.pekko.interop.JadeCorba
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.pekko.interop.agents.JadeForeignAsker
import io.github.kijuky.jade.zio.iiop.Iiop
import zio.Duration
import zio.Queue
import zio.ZIO

import scala.concurrent.duration.*

/** ZIO のプラットフォームに足した IIOP の MTP で、オリジナルの JADE とメッセージを往復させます。 */
class ZioIiopSuite extends munit.FunSuite {
  override val munitTimeout: FiniteDuration = 90.seconds
  private val any = Endpoint.loopback(Port.Any)
  private val asker = classOf[JadeForeignAsker].getName

  private def corba(agents: String*) =
    ZIO.fromAutoCloseable(ZIO.attemptBlocking(JadeCorba.start(agents*)))

  test("IIOP で、JADE のエージェントに尋ねて答えを受け取る") {
    val reply =
      ZioTesting.run(Duration.fromSeconds(80))(for {
        platform <- ZioPlatform.local(PlatformName("orb"))
        ior <- platform.install(Iiop.at(any))
        jade <- corba()
        got <- Queue.unbounded[AclMessage]
        _ <- platform.spawn(LocalName("judge"), ZioTesting.recorder(got))
        to = AgentId("answerer@corba", Seq(TransportAddress(jade.address)))
        // 返事は IIOP で受けたいので、返事の宛先のアドレスを IOR だけにします
        _ <-
          platform.send(
            AclMessage(Performative.Request, Seq(to), "hello").copy(
              sender = Some(AgentId("judge@orb", Seq(ior)))
            )
          )
        reply <- got.take
      } yield reply.content)
    assertEquals(reply, "jade:hello")
  }

  test("IIOP で、JADE のエージェントから尋ねられて答える") {
    val report =
      ZioTesting.run(Duration.fromSeconds(80))(for {
        platform <- ZioPlatform.local(PlatformName("orb"))
        ior <- platform.install(Iiop.at(any))
        got <- Queue.unbounded[AclMessage]
        _ <- platform.spawn(LocalName("judge"), ZioTesting.recorder(got))
        _ <- platform.spawn(LocalName("echo"), ZioTesting.echo("zio"))
        _ <- corba(s"asker:$asker(echo@orb,$ior,judge@orb)")
        report <- got.take
      } yield report.content)
    assertEquals(report, "zio:hello")
  }

  test("ZIO のメインに参加した JADE のコンテナーから、IIOP の宛先に送れる") {
    val report =
      ZioTesting.run(Duration.fromSeconds(80))(for {
        main <- ZioPlatform.main(PlatformName("net"), any, any)
        _ <- main.install(Iiop.at(any))
        jade <- corba()
        got <- Queue.unbounded[AclMessage]
        _ <- main.spawn(LocalName("judge"), ZioTesting.recorder(got))
        _ <-
          ZIO.fromAutoCloseable(ZIO.attemptBlocking({
            JadeProcesses.jadeResource(
              JadeProcesses.startJadeContainer(
                main.containerPort.getOrElse(Port.Any),
                s"asker:$asker(answerer@corba,${jade.address})"
              )
            )
          }))
        report <- got.take
      } yield report.content)
    assertEquals(report, "jade:hello")
  }
}
