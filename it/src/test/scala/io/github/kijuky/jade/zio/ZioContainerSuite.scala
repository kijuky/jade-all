package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.cluster.JadeTools
import io.github.kijuky.jade.pekko.interop.agents.JadeAdminAgent
import jade.wrapper.AgentContainer
import zio.ZIO

import scala.concurrent.Promise as FuturePromise
import scala.concurrent.duration.*

/** ZIO のコンテナーが、オリジナルの JADE のメインコンテナーに JICP で参加して、JADE のエージェントと往復します。 */
class ZioContainerSuite extends munit.FunSuite {
  override val munitTimeout: FiniteDuration = 90.seconds

  test("JADE のメインコンテナーに参加して、両方向で尋ねて答え、AMS から操作できる") {
    val mainPort = ContainerTools.freePort
    val main = JadeTools.echoMain(mainPort)
    val replies =
      ZioTesting.run(for {
        zio <- ZioPlatform.join(Endpoint.loopback(mainPort))
        _ <- zio.spawn(LocalName("zio-echo"), ZioTesting.echo("zio"))
        toZio <-
          ZIO.attemptBlocking(
            JadeTools.jadeAsks(main, "asker1", "zio-echo")
          )
        toJade <-
          ZioTesting.asks(zio, "asker2", AgentId(s"jade-echo@${zio.name}"))
        report <- administer(main, zio)
      } yield (zio.name.toString, toZio, toJade, report))
    main.getPlatformController.kill()
    assertEquals(
      replies,
      (
        "net",
        Some("zio:こんにちは"),
        Some("jade:hello"),
        Seq(
          "suspended=true,zio:hi",
          "created=INFORM,made:hi,FAILURE",
          "killed=INFORM,true",
          "exited=INFORM,true"
        ).mkString(" ")
      )
    )
  }

  // JADE の AMS を通して、ZIO のコンテナーのエージェントを中断し、作り、止め、コンテナーを閉じます
  private def administer(main: AgentContainer, zio: ZioPlatform) =
    for {
      container <-
        ZIO.fromOption(zio.containerName).orElseFail(
          IllegalStateException("no container name")
        )
      report = FuturePromise[String]()
      admin =
        JadeAdminAgent(container, "zio-echo", classOf[EchoProvider], report)
      _ <- ZIO.attemptBlocking(main.acceptNewAgent("admin", admin).start())
      done <- ZIO.fromFuture(_ => report.future)
    } yield done
}
