package io.github.kijuky.jade.pekko.cluster

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeEchoAgent
import io.github.kijuky.jade.pekko.interop.JadeProcesses

import java.util.concurrent.TimeUnit
import scala.util.Using

/** バックアップを 2 つ置いて、2 回引き継ぐことを、オリジナルの JADE で確かめます。 */
class RingTakeoverSuite extends RecoveryTools {

  private val replication =
    "jade.core.replication.MainReplicationService;" +
      "jade.core.replication.AddressNotificationService"

  // 閉じ方は、障害と同じ強制終了です。JADE は普通に終了すると、コンテナーもすべて終了させます
  private def jadeBackup(port: Port): () => AutoCloseable =
    () => {
      val backup =
        JadeProcesses.boot(
          Seq(
            "-backupmain",
            "-host",
            "127.0.0.1",
            "-port",
            port.toString,
            "-local-host",
            "127.0.0.1",
            "-local-port",
            ContainerTools.freePort.toString,
            "-services",
            replication
          )
        )
      () => {
        backup.destroyForcibly().waitFor()
        ()
      }
    }

  // 引き継いだ後のコンテナーも、まとめて閉じます
  private def standbyOf(port: Port): () => AutoCloseable =
    () => {
      val standby =
        ContainerTools.await(
          PekkoPlatform.standby(
            Endpoint.loopback(port),
            ContainerTools.freePort
          )
        )
      () => {
        standby.takenOver.value.flatMap(_.toOption).foreach(_.close())
        standby.close()
      }
    }

  // バックアップを 2 つ順に起動して、先頭から順に止め、2 回とも引き継げることを確かめます
  private def takesOverTwice(port: Port, stopMain: () => Unit)(
      first: () => AutoCloseable,
      second: () => AutoCloseable
  ): Unit = {
    val echoing =
      JadeProcesses.startJadeContainer(
        port,
        s"jade-echo:${classOf[JadeEchoAgent].getName}"
      )
    Using.resource(JadeProcesses.jadeResource(echoing))(_ => {
      val judge = Judge()
      withMember(port, judge)(member => {
        until(judge, "jade:hello", 20)(greet(member, judge))
        // 途中で失敗してもバックアップが残らないように、1 つ目も Using で閉じます
        Using.resource(first())(one => {
          TimeUnit.SECONDS.sleep(5)
          Using.resource(second())(_ => {
            TimeUnit.SECONDS.sleep(5)
            stopMain()
            TimeUnit.SECONDS.sleep(12)
            greetAfterTakeover(member, judge)
            one.close()
            TimeUnit.SECONDS.sleep(20)
            judge.got.clear()
            until(judge, "jade:hello", 20)(n => greet(member, judge)(200 + n))
          })
        })
      })
    })
  }

  private def withPekkoMain(body: (Port, () => Unit) => Unit): Unit = {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("net"), port = Port.Any)
      )
    )(main => {
      body(ContainerTools.joinPort(main), () => main.close())
    })
  }

  private def withJadeMain(body: (Port, () => Unit) => Unit): Unit = {
    val port = ContainerTools.freePort
    val main =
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
          replication
        )
      )
    Using.resource(JadeProcesses.jadeResource(main))(_ => {
      ContainerTools.joinWhenReady(
        port,
        Security.none,
        "probe",
        ContainerTools.echo
      ).close()
      body(
        port,
        () => {
          main.destroyForcibly().waitFor()
          ()
        }
      )
    })
  }

  test("Pekko のメインと JADE のバックアップ 2 つで、2 回引き継ぐ") {
    withPekkoMain((port, stop) => {
      takesOverTwice(port, stop)(jadeBackup(port), jadeBackup(port))
    })
  }

  test("Pekko のメインと Pekko のバックアップ 2 つで、2 回引き継ぐ") {
    withPekkoMain((port, stop) => {
      takesOverTwice(port, stop)(standbyOf(port), standbyOf(port))
    })
  }

  test("JADE のメインと Pekko のバックアップ 2 つで、2 回引き継ぐ") {
    withJadeMain((port, stop) => {
      takesOverTwice(port, stop)(standbyOf(port), standbyOf(port))
    })
  }

  test("JADE のバックアップの後ろに Pekko のバックアップを置いて、2 回引き継ぐ") {
    withPekkoMain((port, stop) => {
      takesOverTwice(port, stop)(jadeBackup(port), standbyOf(port))
    })
  }

  test("Pekko のバックアップの後ろに JADE のバックアップを置いて、2 回引き継ぐ") {
    withPekkoMain((port, stop) => {
      takesOverTwice(port, stop)(standbyOf(port), jadeBackup(port))
    })
  }
}
