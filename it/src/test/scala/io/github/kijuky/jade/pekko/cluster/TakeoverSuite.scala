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

/** メインコンテナーが止まるとバックアップが引き継ぐことを、オリジナルの JADE で確かめます。 */
class TakeoverSuite extends RecoveryTools {

  test("レプリケーションを有効にした JADE のメインが止まっても、Pekko のコンテナーは引き継いだ側と話せる") {
    val port = ContainerTools.freePort
    val backupPort = ContainerTools.freePort.toString
    val replication =
      "jade.core.replication.MainReplicationService;" +
        "jade.core.replication.AddressNotificationService"
    def jadeMain(local: String, options: Seq[String]) =
      JadeProcesses.boot(
        Seq(
          "-host",
          "127.0.0.1",
          "-port",
          port.toString,
          "-local-host",
          "127.0.0.1",
          "-local-port",
          local,
          "-services",
          replication
        ) ++ options
      )
    val echoAgent = s"jade-echo:${classOf[JadeEchoAgent].getName}"
    val leader = jadeMain(port.toString, Seq("-platform-id", "ring"))
    Using.resource(JadeProcesses.jadeResource(leader))(_ => {
      // バックアップのメインより前に起動を確かめます
      awaitMain(port)
      val backup =
        jadeMain(backupPort, Seq("-backupmain", "-agents", echoAgent))
      Using.resource(JadeProcesses.jadeResource(backup))(_ => {
        withGreetingMember(port)((member, judge) => {
          leader.destroyForcibly().waitFor()
          // 引き継いだ後は、新しいメインを通してエージェントを起動できます
          TimeUnit.SECONDS.sleep(10)
          greetAfterTakeover(member, judge)
        })
      })
    })
  }

  test("Pekko のメインが止まるとバックアップが引き継ぎ、JADE と Pekko のコンテナーと話せる") {
    val port = ContainerTools.freePort
    val leader =
      ContainerTools.await(PekkoPlatform.main(PlatformName("net"), port))
    val standby =
      ContainerTools.await(
        PekkoPlatform.standby(Endpoint.loopback(port), ContainerTools.freePort)
      )
    val jade =
      JadeProcesses.startJadeContainer(
        port,
        s"jade-echo:${classOf[JadeEchoAgent].getName}"
      )
    Using.resource(JadeProcesses.jadeResource(jade))(_ => {
      val judge = Judge()
      withMember(port, judge)(member => {
        Using.resource(leader)(_ => {
          until(judge, "jade:hello", 20)(greet(member, judge))
          // バックアップが状態を受け取り直すのを待ちます
          TimeUnit.SECONDS.sleep(3)
        })
        Using.resource(standby)(_ => {
          Using.resource(ContainerTools.await(standby.takenOver))(_ => {
            greetAfterTakeover(member, judge)
          })
        })
      })
    })
  }

  test("Pekko のメインが止まると、JADE のバックアップのメインが引き継ぐ") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("net"), port = Port.Any)
      )
    )(main => {
      val port = ContainerTools.joinPort(main)
      val replication =
        "jade.core.replication.MainReplicationService;" +
          "jade.core.replication.AddressNotificationService"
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
            replication,
            "-agents",
            s"jade-echo:${classOf[JadeEchoAgent].getName}"
          )
        )
      Using.resource(JadeProcesses.jadeResource(backup))(_ => {
        withGreetingMember(port)((member, judge) => {
          main.close()
          TimeUnit.SECONDS.sleep(5)
          greetAfterTakeover(member, judge)
        })
      })
    })
  }

  test("JADE のメインが止まると、Pekko のバックアップのメインが引き継ぐ") {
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
          "jade.core.replication.MainReplicationService;" +
            "jade.core.replication.AddressNotificationService"
        )
      )
    Using.resource(JadeProcesses.jadeResource(main))(_ => {
      awaitMain(port)
      val jade =
        JadeProcesses.startJadeContainer(
          port,
          s"jade-echo:${classOf[JadeEchoAgent].getName}"
        )
      Using.resource(JadeProcesses.jadeResource(jade))(_ => {
        withGreetingMember(port)((member, judge) => {
          val standby =
            ContainerTools.await(
              PekkoPlatform.standby(
                Endpoint.loopback(port),
                ContainerTools.freePort
              )
            )
          Using.resource(standby)(_ => {
            TimeUnit.SECONDS.sleep(3)
            main.destroyForcibly().waitFor()
            Using.resource(ContainerTools.await(standby.takenOver))(_ => {
              greetAfterTakeover(member, judge)
            })
          })
        })
      })
    })
  }

  // 参加できるまで待って、メインコンテナーの起動を確かめます
  private def awaitMain(port: Port): Unit = {
    ContainerTools
      .joinWhenReady(port, Security.none, "probe", ContainerTools.echo)
      .close()
  }
}
