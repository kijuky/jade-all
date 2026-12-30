package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeEchoAgent
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.pekko.interop.JadeReporterAgent
import zio.Duration
import zio.Queue
import zio.Scope
import zio.ZIO

import scala.concurrent.duration.*

/** ZIO のメインコンテナーに、オリジナルの JADE、ZIO、Pekko のコンテナーが参加して、尋ねて答えます。 */
class ZioMainSuite extends munit.FunSuite {
  override val munitTimeout: FiniteDuration = 90.seconds
  private val any = Endpoint.loopback(Port.Any)

  private def started: ZIO[Scope, Throwable, ZioPlatform] =
    ZioPlatform.main(PlatformName("net"), any, any)

  private def leader(main: ZioPlatform): Endpoint =
    Endpoint.loopback(main.containerPort.getOrElse(Port.Any))
  // 同じ JVM の JADE は前のテストの状態が残るので、参加する JADE は別の JVM で起動します
  test("オリジナルの JADE のコンテナーが参加して、両方向で尋ねて答える") {
    val reporter = classOf[JadeReporterAgent].getName
    val replies =
      ZioTesting.run(Duration.fromSeconds(80))(for {
        main <- started
        _ <- main.spawn(LocalName("zio-echo"), ZioTesting.echo("zio"))
        judged <- Queue.unbounded[AclMessage]
        _ <- main.spawn(LocalName("judge"), ZioTesting.recorder(judged))
        port = main.containerPort.getOrElse(Port.Any)
        agents =
          s"jade-echo:${classOf[JadeEchoAgent].getName};" +
            s"reporter:$reporter(zio-echo)"
        _ <-
          ZIO.fromAutoCloseable(ZIO.attemptBlocking({
            JadeProcesses.jadeResource(
              JadeProcesses.startJadeContainer(port, agents)
            )
          }))
        toZio <- judged.take
        toJade <- ZioTesting.asks(main, "asker", AgentId("jade-echo@net"))
      } yield (toZio.content, toJade))
    assertEquals(replies, ("zio:こんにちは", Some("jade:hello")))
  }

  test("ZIO のコンテナーが参加して、コンテナーをまたいで両方向で尋ねて答える") {
    val replies =
      ZioTesting.run(Duration.fromSeconds(60))(for {
        main <- started
        _ <- main.spawn(LocalName("main-echo"), ZioTesting.echo("main"))
        member <- ZioPlatform.join(leader(main))
        _ <- member.spawn(LocalName("zio-echo"), ZioTesting.echo("member"))
        toMember <- ZioTesting.asks(main, "asker1", AgentId("zio-echo@net"))
        toMain <- ZioTesting.asks(member, "asker2", AgentId("main-echo@net"))
      } yield (main.containerName.map(_.toString), toMember, toMain))
    assertEquals(
      replies,
      (Some("Main-Container"), Some("member:hello"), Some("main:hello"))
    )
  }

  test("Pekko のコンテナーが参加して、尋ねて答える") {
    val replies =
      ZioTesting.run(Duration.fromSeconds(60))(for {
        main <- started
        // close は待つので、ZIO のスレッドを止めないように閉じます
        pekko <-
          ZIO.acquireRelease(
            ZIO.fromFuture(_ => PekkoPlatform.join(leader(main)))
          )(found => ZIO.attemptBlocking(found.close()).ignore)
        _ <-
          ZIO.fromFuture(_ => {
            pekko.spawn(LocalName("pekko-echo"), ContainerTools.echo)
          })
        toPekko <- ZioTesting.asks(main, "asker", AgentId("pekko-echo@net"))
      } yield toPekko)
    assertEquals(replies, Some("pekko:hello"))
  }
}
