package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Topic
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import zio.Duration
import zio.Queue
import zio.Schedule
import zio.ZIO

import java.nio.file.Files

/** メインコンテナーが代わっても、トピックの登録が続くことを確かめます。 */
class ZioTopicTakeoverSuite extends ZioTopicTools {
  // 引き継ぎの前と後に 1 つずつ登録し、2 つのコンテナーのどちらから送っても、両方に届くことを確かめます
  private def takesOverTopics(main: Node, backup: Node): Unit = {
    val heard =
      ZioTesting.run(Duration.fromSeconds(120))(for {
        got <- Queue.unbounded[String]
        port = ContainerTools.freePort
        stop <- stoppable(main(port)).map((_, stop) => stop)
        near <- ZioPlatform.join(Endpoint.loopback(port))
        far <- ZioPlatform.join(Endpoint.loopback(port))
        news = ZioTesting.subscriber(Topic("news"), got)
        _ <- near.spawn(LocalName("early"), news)
        _ <- got.take
        _ <- backup(port)
        _ <- stop
        // 起動できれば、そのコンテナーは新しいメインコンテナーとつながっています
        again = Schedule.spaced(Duration.fromSeconds(1)) && Schedule.recurs(40)
        _ <- near.spawn(LocalName("echo"), ZioTesting.echo("zio")).retry(again)
        _ <- far.spawn(LocalName("late"), news).retry(again)
        _ <- got.take
        one <- spread(got, 2)(near, Topic("news"), "one")
        two <- spread(got, 2)(far, Topic("news"), "two")
      } yield Seq(one, two))
    assertEquals(heard, Seq("early:one late:one", "early:two late:two"))
  }

  test("ZIO のメインを ZIO のバックアップが引き継いでも、トピックで届く") {
    takesOverTopics(zioMain(jade), zioStandby(jade))
  }

  test("JADE のメインを ZIO のバックアップが引き継いでも、トピックで届く") {
    takesOverTopics(jade.main, zioStandby(jade))
  }

  test("ZIO のメインを JADE のバックアップが引き継いでも、トピックで届く") {
    takesOverTopics(zioMain(jade), jade.backup)
  }

  test("起動し直した ZIO のメインにも、戻ったコンテナーの登録が伝わる") {
    val heard =
      ZioTesting.run(Duration.fromSeconds(60))(for {
        got <- Queue.unbounded[String]
        file <-
          ZIO.attemptBlocking(
            Files.createTempDirectory("topics").resolve("containers")
          )
        port = ContainerTools.freePort
        first = ZioRecoveringMain.start(port, file)
        stop <- stoppable(first).map((_, stop) => stop)
        member <- ZioPlatform.join(Endpoint.loopback(port))
        _ <- member.spawn(LocalName("judge"), judge(got))
        news = ZioTesting.subscriber(Topic("news"), got)
        _ <- member.spawn(LocalName("early"), news)
        _ <- got.take
        _ <- jade.listener(port)
        _ <- got.take
        _ <- stop
        main <- ZioRecoveringMain.start(port, file)
        // コンテナーは、起動が終わった後に登録し直すので、伝わるまで送り直します
        one <-
          publish(main, Topic("news"), "one")
            .zipRight(ZIO.sleep(Duration.fromSeconds(1)) *> got.takeAll)
            .map(_.toSet)
            .repeatUntil(_.size == 2)
      } yield one)
    assertEquals(heard, Set("early:one", "listener:one"))
  }
}
