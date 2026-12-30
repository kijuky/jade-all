package io.github.kijuky.jade.pekko.cluster

import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeEchoAgent
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.pekko.interop.JadeReporterAgent

import java.nio.file.Files
import java.nio.file.Path
import java.util.concurrent.TimeUnit
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** メインコンテナーが止まって起動し直しても、コンテナーが戻ることを、オリジナルの JADE で確かめます。 */
class RecoverySuite extends RecoveryTools {

  private val recovery = "jade.core.faultRecovery.FaultRecoveryService"

  test("起動し直した Pekko のメインに、JADE のコンテナーが戻る") {
    val port = ContainerTools.freePort
    val file = Files.createTempDirectory("main").resolve("containers")
    def start() =
      ContainerTools.await(PekkoPlatform.main(PlatformName("net"), port))
    val first = start()
    ContainerTools.await(first.persist(file))
    val jade =
      JadeProcesses.boot(
        Seq(
          "-container",
          "-host",
          "127.0.0.1",
          "-port",
          port.toString,
          "-local-host",
          "127.0.0.1",
          "-local-port",
          ContainerTools.freePort.toString,
          "-services",
          recovery,
          "-agents",
          s"jade-echo:${classOf[JadeEchoAgent].getName}"
        )
      )
    Using.resource(JadeProcesses.jadeResource(jade))(_ => {
      val before = Judge()
      Using.resource(first)(main => {
        ContainerTools.await(main.spawn(LocalName("judge"), before.agent))
        until(before, "jade:hello", 20)(greet(main, before))
      })
      // 閉じたメインは、切れた接続を見てコンテナーを一覧から外しません。外すと、呼び戻せません
      assertEquals(Files.readAllLines(file).size, 2)
      Using.resource(start())(main => {
        val after = Judge()
        ContainerTools.await(main.spawn(LocalName("judge"), after.agent))
        ContainerTools.await(main.persist(file))
        until(after, "jade:hello", 20)(greet(main, after))
      })
    })
  }

  test("起動し直した JADE のメインに、Pekko のコンテナーが戻る") {
    val port = ContainerTools.freePort
    val directory = Files.createTempDirectory("main")
    def main(agents: Seq[String]) =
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
          "recovered",
          "-services",
          recovery,
          "-jade_core_faultRecovery_FSPersistentStorage_location",
          directory.toString
        ) ++ agents
      )
    val first = main(Nil)
    val judge = Judge()
    val member =
      Using.resource(JadeProcesses.jadeResource(first))(_ => {
        val joined =
          ContainerTools.joinWhenReady(
            port,
            Security.none,
            "pekko-echo",
            ContainerTools.echo
          )
        ContainerTools.await(joined.spawn(LocalName("judge"), judge.agent))
        // 参加を受け付けた後で保存されるので、保存されるまで待ちます
        awaitStored(directory, 100)
        // 後始末をさせずに止めて、残した一覧が消えないようにします
        first.destroyForcibly().waitFor()
        joined
      })
    Using.resource(member)(_ => {
      val report = classOf[JadeReporterAgent].getName
      val second =
        main(Seq("-agents", s"jade-echo:${classOf[JadeEchoAgent].getName}"))
      Using.resource(JadeProcesses.jadeResource(second))(_ => {
        // メインの起動が終わるのを、確かめ用のコンテナーの参加で待ちます
        ContainerTools.joinWhenReady(
          port,
          Security.none,
          "probe",
          ContainerTools.echo
        ).close()
        // 戻った後は、こちらに居るエージェントに、JADE の側から尋ねられます
        // Pekko のコンテナーが参加し直すのは少し後なので、答えが来るまで尋ね直します
        @tailrec
        def ask(tries: Int): String = {
          val asking =
            JadeProcesses.startJadeContainer(
              port,
              s"reporter:$report(pekko-echo)"
            )
          val answer =
            Using.resource(JadeProcesses.jadeResource(asking))(_ => {
              Option(judge.got.poll(10, TimeUnit.SECONDS))
            })
          answer match {
            case Some(found) => found
            case None        =>
              assert(tries > 0, "no answer")
              ask(tries - 1)
          }
        }
        assertEquals(ask(5), "pekko:こんにちは")
      })
    })
  }

  // JADE のメインが、プラットフォームの名前とコンテナーを保存し終えるまで待ちます
  @tailrec
  private def awaitStored(directory: Path, tries: Int): Unit = {
    val names =
      Using.resource(Files.list(directory))(files => {
        files.iterator.asScala.map(_.getFileName.toString).toSeq
      })
    val stored =
      names.exists(_.startsWith("platform")) &&
        names.exists(_.contains("-node"))
    if (!stored) {
      assert(tries > 0, s"not stored: $names")
      TimeUnit.MILLISECONDS.sleep(100)
      awaitStored(directory, tries - 1)
    }
  }
}
