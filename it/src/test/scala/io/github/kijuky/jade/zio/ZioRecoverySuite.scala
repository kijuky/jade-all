package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.security.SecuredPlatform
import zio.Duration
import zio.Schedule
import zio.ZIO

import java.nio.file.Files
import java.nio.file.Path

/** ZIO のメインコンテナーが止まって起動し直しても、参加していたコンテナーが戻ることを確かめます。 */
class ZioRecoverySuite extends SecuredPlatform with ZioClusterTools {
  private val nodes = JadeNodes(None)

  private def file: ZIO[Any, Throwable, Path] =
    ZIO.attemptBlocking(
      Files.createTempDirectory("recovery").resolve("containers")
    )

  // 残したコンテナーの数です。1 行目はプラットフォームの名前です
  private def stored(file: Path) =
    ZIO.attemptBlocking(
      if (Files.exists(file)) Files.readAllLines(file).size - 1 else 0
    )

  // close は待つので、ZIO のスレッドを止めないように閉じます
  private def pekko(leader: Endpoint) =
    for {
      member <-
        ZIO.acquireRelease(ZIO.fromFuture(_ => PekkoPlatform.join(leader)))(
          joined => { ZIO.attemptBlocking(joined.close()).ignore }
        )
      _ <-
        ZIO.fromFuture(_ => {
          member.spawn(LocalName("pekko-echo"), ContainerTools.echo)
        })
    } yield ()

  // 別の JVM の ZIO のメインコンテナーです。止めるときは、障害と同じ強制終了をします
  private def killableMain(port: Port, file: Path) =
    ZIO.acquireRelease(
      ZIO.attemptBlocking(ZioRecoveringMain.boot(port, file))
    )(process => {
      ZIO.attemptBlocking(process.destroyForcibly().waitFor()).ignore
    })

  test("強制終了した ZIO のメインを起動し直すと、JADE、Pekko、ZIO のコンテナーが戻る") {
    ZioTesting.run(Duration.fromSeconds(140))(for {
      file <- file
      port = ContainerTools.freePort
      leader = Endpoint.loopback(port)
      crash <- stoppable(killableMain(port, file)).map((_, stop) => stop)
      member <-
        ZioPlatform
          .join(leader)
          .retry(Schedule.spaced(Duration.fromMillis(500)))
      _ <- member.spawn(LocalName("zio-echo"), ZioTesting.echo("zio"))
      _ <- nodes.container(port)
      _ <- pekko(leader)
      _ <- greet(member, "jade-echo", "jade:hello")
      before <- stored(file)
      _ <- crash
      main <- ZioRecoveringMain.start(port, file)
      // 新しいメインから、戻ったコンテナーのエージェントに尋ねます
      _ <- greet(main, "jade-echo", "jade:hello")
      _ <- greet(main, "pekko-echo", "pekko:hello")
      _ <- greet(main, "zio-echo", "zio:hello")
      // 戻ったコンテナーからも、新しいメインを通して尋ねます
      _ <- greet(member, "jade-echo", "jade:hello")
      after <- stored(file)
    } yield assertEquals((before, after), (3, 3)))
  }

  test("引き継いだ ZIO のメインも復旧に備えられ、止まって起動し直すとコンテナーが戻る") {
    ZioTesting.run(Duration.fromSeconds(140))(for {
      file <- file
      port = ContainerTools.freePort
      backup = Endpoint.loopback(ContainerTools.freePort)
      stopFirst <-
        stoppable(ZioRecoveringMain.start(port, file)).map((_, stop) => stop)
      // 引き継いだメインは、バックアップの Scope で閉じます
      (standby, stopSecond) <-
        stoppable(ZioPlatform.standby(Endpoint.loopback(port), backup, any))
      member <- ZioPlatform.join(Endpoint.loopback(port))
      _ <- nodes.container(port)
      _ <- greet(member, "jade-echo", "jade:hello")
      _ <- stopFirst
      taken <- standby.takenOver
      _ <- greet(taken, "jade-echo", "jade:hello")
      // 前のメインと同じファイルに残します。参加しているコンテナーは、そのまま使えます
      _ <- taken.persist(file)
      _ <- greet(taken, "jade-echo", "jade:hello")
      // バックアップだったノードは、呼び戻しても、もう参加しません
      later <- ZioPlatform.join(backup)
      _ <- greet(later, "jade-echo", "jade:hello")
      inherited <- stored(file)
      _ <- stopSecond
      main <- ZioRecoveringMain.start(backup.port, file)
      _ <- greet(main, "jade-echo", "jade:hello")
      _ <- greet(member, "jade-echo", "jade:hello")
    } yield assertEquals(inherited, 3))
  }

  test("JADE-S のメインを起動し直しても、コンテナーは同じユーザーの権限で戻る") {
    val result =
      ZioTesting.run(Duration.fromSeconds(60))(for {
        file <- file
        port = ContainerTools.freePort
        leader = Endpoint.loopback(port)
        start =
          ZioPlatform
            .main(PlatformName("net"), leader, any, Security.none, realm)
            .tap(_.persist(file))
        stopFirst <- stoppable(start).map((_, stop) => stop)
        member <- ZioPlatform.join(leader, any, any, Security.none, bob)
        _ <- member.spawn(LocalName("bob-1"), ZioTesting.echo("bob"))
        _ <- stopFirst
        main <- start
        _ <- main.platformNames.repeatUntil(_.contains(LocalName("bob-1")))
        // 起動は、新しいメインが、戻ったコンテナーのユーザーの権限を確かめて許します
        allowed <- member.spawn(LocalName("bob-2"), ZioTesting.echo("x")).either
        refused <- member.spawn(LocalName("eve"), ZioTesting.echo("x")).either
      } yield (allowed.isRight, refused.isLeft))
    assertEquals(result, (true, true))
  }
}
