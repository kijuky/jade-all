package io.github.kijuky.jade.pekko.jicp.frontend

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.FrontEnds
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeOutput
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.pekko.interop.agents.JadeStateAgent
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.nio.file.Files
import java.time.Clock
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.concurrent.duration.*
import scala.concurrent.duration.Duration
import scala.util.Using

/** 分割コンテナーの FrontEnd を使うテストのユーティリティです。 */
trait FrontEndTools extends JadeOutput {

  override val munitTimeout: Duration = 90.seconds

  protected def microBoot(port: Port, options: Seq[String]): Process =
    microBoot(Nil, port, options)

  protected def microBoot(
      properties: Seq[String],
      port: Port,
      options: Seq[String]
  ): Process = {
    val log = Files.createTempFile("microboot", ".log")
    val java = s"${System.getProperty("java.home")}/bin/java"
    val command =
      (java +: properties) ++ Seq(
        "-cp",
        JadeProcesses.classpath,
        "jade.MicroBoot",
        "-host",
        "127.0.0.1",
        "-port",
        port.toString
      ) ++ options
    ProcessBuilder(
      command*
    ).redirectErrorStream(true).redirectOutput(log.toFile).start()
  }

  // 受け取った内容を順に取り出せるエージェントです
  protected def judge(got: LinkedBlockingQueue[String]): PekkoAgent =
    PekkoAgent(_ => {
      Behaviors.receiveMessage[AclMessage](message => {
        got.put(message.content)
        Behaviors.same
      })
    })

  protected def send(
      main: PekkoPlatform,
      name: String,
      message: AclMessage
  ): Unit = {
    val definition =
      PekkoAgent(context => {
        context.send(message)
        Behaviors.stopped
      })
    ContainerTools.await(main.spawn(LocalName(name), definition))
    ()
  }

  // メインコンテナーと judge を用意して、body の後で閉じます
  protected def withJudge(
      body: (PekkoPlatform, LinkedBlockingQueue[String]) => Unit
  ): Unit = {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("net"), port = Port.Any)
      )
    )(main => {
      val got = LinkedBlockingQueue[String]()
      ContainerTools.await(main.spawn(LocalName("judge"), judge(got)))
      body(main, got)
    })
  }

  // メインコンテナーと judge と FrontEnd のエンドポイントを用意して、body の後で閉じます
  protected def withFrontEnds(security: Security)(
      body: (PekkoPlatform, LinkedBlockingQueue[String], FrontEnds) => Unit
  ): Unit = {
    withJudge((main, got) => {
      val serving =
        FrontEnds.serve(
          Endpoint.loopback(ContainerTools.joinPort(main)),
          Endpoint.loopback(Port.Any),
          security
        )
      Using.resource(ContainerTools.await(serving))(body(main, got, _))
    })
  }

  // 中身が `wanted` のものが来るまで、ほかの通知を読み捨てます
  protected def awaitContent(
      got: LinkedBlockingQueue[String],
      wanted: String
  ): Unit = {
    val clock = Clock.systemUTC()
    val deadline = clock.instant.plusSeconds(30)
    val found =
      Iterator
        .continually(Option(got.poll(1, TimeUnit.SECONDS)))
        .takeWhile(_ => clock.instant.isBefore(deadline))
        .exists(_.contains(wanted))
    assert(found, s"no $wanted")
  }

  // judge に返事をさせて、state に尋ねます
  protected def askState(main: PekkoPlatform): Unit = {
    val request =
      AclMessage(
        Performative.Request,
        Seq(main.agentId(LocalName("state"))),
        "hello"
      )
    send(
      main,
      "asker",
      request.copy(replyTo = Seq(main.agentId(LocalName("judge"))))
    )
    ()
  }

  // 少しの間、何も届かないことを確かめます
  protected def assertQuiet(got: LinkedBlockingQueue[String]): Unit = {
    TimeUnit.SECONDS.sleep(2)
    got.clear()
    assertEquals(Option(got.poll(2, TimeUnit.SECONDS)), None)
  }

  protected def modify(
      main: PekkoPlatform,
      name: String,
      state: String
  ): AclMessage =
    AclMessage(
      Performative.Request,
      Seq(main.agentId(LocalName("ams"))),
      "((action (agent-identifier :name ams@net) (modify " +
        "(ams-agent-description :name (agent-identifier :name " +
        s"$name@net) :state $state))))"
    ).copy(
      language = "fipa-sl",
      ontology = "FIPA-Agent-Management",
      protocol = "fipa-request"
    )

  protected def stateAgent: Seq[String] =
    Seq(
      "-reconnection-retry-time",
      "1000",
      "-agents",
      s"state:${classOf[JadeStateAgent].getName}"
    )
}
