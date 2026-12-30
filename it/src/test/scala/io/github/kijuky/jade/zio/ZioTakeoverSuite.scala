package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeEchoAgent
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.pekko.interop.JadeReporterAgent
import zio.Duration
import zio.Exit
import zio.Queue
import zio.Scope
import zio.ZEnvironment
import zio.ZIO

import scala.concurrent.duration.*

/** メインコンテナーが止まると、ZIO のバックアップが引き継ぐことを、オリジナルの JADE で確かめます。 */
class ZioTakeoverSuite extends munit.FunSuite {
  override val munitTimeout: FiniteDuration = 120.seconds
  private val any = Endpoint.loopback(Port.Any)
  private val echo = s"jade-echo:${classOf[JadeEchoAgent].getName}"

  test("JADE のメインが止まると、ZIO のバックアップのメインが引き継ぎ、JADE のコンテナーと話せる") {
    val port = ContainerTools.freePort
    val reply =
      ZioTesting.run(Duration.fromSeconds(100))(for {
        main <- jade(jadeMain(port))
        _ <- ZIO.attemptBlocking(awaitMain(port))
        _ <- jade(JadeProcesses.startJadeContainer(port, echo))
        standby <- ZioPlatform.standby(Endpoint.loopback(port), any, any)
        // バックアップが状態を受け取るのを待ちます
        _ <- ZIO.sleep(Duration.fromSeconds(3))
        _ <- ZIO.attemptBlocking(main.destroyForcibly().waitFor())
        taken <- standby.takenOver
        answer <- greet(taken, AgentId("jade-echo@ring"))
      } yield (taken.containerName.map(_.toString), answer))
    assertEquals(reply, (Some("Main-Container"), Some("jade:hello")))
  }

  test("ZIO のメインが止まると、ZIO のバックアップのメインが引き継ぎ、JADE のコンテナーと話せる") {
    val reporter = classOf[JadeReporterAgent].getName
    val replies =
      ZioTesting.run(Duration.fromSeconds(100))(for {
        leading <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
        main <-
          ZioPlatform
            .main(PlatformName("net"), any, any)
            .provideEnvironment(ZEnvironment(leading))
        _ <- main.spawn(LocalName("zio-echo"), ZioTesting.echo("zio"))
        judged <- Queue.unbounded[AclMessage]
        _ <- main.spawn(LocalName("judge"), ZioTesting.recorder(judged))
        port = main.containerPort.getOrElse(Port.Any)
        standby <- ZioPlatform.standby(Endpoint.loopback(port), any, any)
        _ <-
          jade(
            JadeProcesses.startJadeContainer(
              port,
              s"$echo;reporter:$reporter(zio-echo)"
            )
          )
        before <- judged.take
        _ <- ZIO.sleep(Duration.fromSeconds(3))
        _ <- leading.close(Exit.unit)
        taken <- standby.takenOver
        after <- greet(taken, AgentId("jade-echo@net"))
      } yield (before.content, after))
    assertEquals(replies, ("zio:こんにちは", Some("jade:hello")))
  }

  // JADE のコンテナーが新しいメインに付け替わるまで、尋ね直します
  private def greet(platform: ZioPlatform, to: AgentId) =
    ZIO
      .iterate((0, Option.empty[String]))({ case (count, answer) =>
        count < 10 && !answer.contains("jade:hello")
      })({ case (count, _) =>
        ZioTesting
          .asks(platform, s"asker-$count", to)
          .delay(Duration.fromSeconds(1))
          .map(answer => (count + 1, answer))
      })
      .map({ case (_, answer) => answer })

  private def jade(process: => Process) =
    ZIO.acquireRelease(ZIO.attemptBlocking(process))(started => {
      ZIO.attemptBlocking(JadeProcesses.jadeResource(started).close()).ignore
    })

  private def jadeMain(port: Port): Process =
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
        "ring",
        "-services",
        "jade.core.replication.MainReplicationService;" +
          "jade.core.replication.AddressNotificationService"
      )
    )

  // 参加できるまで待って、メインコンテナーの起動を確かめます
  private def awaitMain(port: Port): Unit = {
    ContainerTools
      .joinWhenReady(port, Security.none, "probe", ContainerTools.echo)
      .close()
  }
}
