package io.github.kijuky.jade.pekko.interop

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.pekko.interop.agents.JadeConformanceAgent
import io.github.kijuky.jade.pekko.interop.agents.JadeControllerAgent
import io.github.kijuky.jade.pekko.interop.agents.JadeOperatorAgent
import io.github.kijuky.jade.pekko.interop.agents.JadeSnifferAgent
import io.github.kijuky.jade.pekko.interop.agents.JadeWatcherAgent
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.util.concurrent.TimeUnit
import scala.concurrent.Await
import scala.concurrent.Promise
import scala.concurrent.duration.*
import scala.concurrent.duration.Duration
import scala.util.Using

/** オリジナルの JADE のコンテナーから、こちらのメインコンテナーを管理します。 */
class JadeManagementSuite extends JadeOutput {
  override val munitTimeout: Duration = 90.seconds

  test("JADE の DFService と AMSService が、そのまま使える") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("net"), port = Port.Any)
      )
    )(pekko => {
      val report = Promise[String]()
      ContainerTools.await(
        pekko.spawn(
          LocalName("judge"),
          PekkoAgent(_ => {
            Behaviors.receiveMessage[AclMessage](message => {
              report.success(message.content)
              Behaviors.same
            })
          })
        )
      )
      ContainerTools.await(
        pekko.spawn(
          LocalName("mirror"),
          PekkoAgent(context => {
            Behaviors.receiveMessage[AclMessage](message => {
              val reply = message.reply(Performative.Inform)
              context.send(reply.copy(byteContent = message.byteContent))
              Behaviors.same
            })
          })
        )
      )
      val agent = classOf[JadeConformanceAgent].getName
      val jade =
        JadeProcesses.startJadeContainer(
          ContainerTools.joinPort(pekko),
          s"checker:$agent"
        )
      Using.resource(JadeProcesses.jadeResource(jade))(_ => {
        assertEquals(
          Await.result(report.future, 60.seconds),
          Seq(
            "again=already-registered",
            "modified=b",
            "missing=not-registered",
            "added=watched",
            "removed=1",
            "cancelled=INFORM",
            "found=1",
            "twice=already-registered",
            "absent=not-registered",
            "clash=true",
            "twin=true,true",
            "described=1,0,0,String:5,String:007",
            "bytes=true"
          ).mkString(" ")
        )
      })
    })
  }

  test("JADE の管理の操作を、Pekko の AMS が受ける") {
    judged("operator", classOf[JadeOperatorAgent])((pekko, jade, report) => {
      assertEquals(
        report,
        Seq(
          "locations=Main-Container,Container-1",
          "main=INFORM,made:hi,Main-Container,true",
          "member=INFORM,jade:hi",
          "search=1,true",
          "suspended=true,made:hi,true,jade:hi",
          "killed=INFORM,true,INFORM,true",
          "mtp=INFORM,INFORM"
        ).mkString(" ")
      )
      // shutdown-platform で、両方のコンテナーが終了します
      Await.result(pekko.whenClosed, 30.seconds)
      assert(jade.waitFor(30, TimeUnit.SECONDS))
    })
  }

  test("JADE の監視ツールが、プラットフォームのイベントを受け取る") {
    judged("watcher", classOf[JadeWatcherAgent])((_, _, report) => {
      assertEquals(
        report,
        Seq(
          "first=Meta_Reset-Events",
          "containers=Main-Container,Container-1",
          "mtps=1",
          "born=ams,df,judge,pekko-echo,watcher",
          "made@Main-Container,Suspended-Agent,Resumed-Agent,Dead-Agent",
          "remote@Container-1,Suspended-Agent,Resumed-Agent,Dead-Agent",
          "Added-MTP,Removed-MTP"
        ).mkString(" ")
      )
    })
  }

  test("JADE の Sniffer と Introspector の依頼で、通信と状態を通知する") {
    judged("sniffer", classOf[JadeSnifferAgent])((_, _, report) => {
      assertEquals(
        report,
        Seq(
          "sniff=INFORM,pekko-echo>sniffer:sent,sniffer>pekko-echo:posted,INFORM",
          "sniff=INFORM,sniffer>watched:posted,watched>sniffer:sent,INFORM",
          "debug=INFORM,Active->Suspended,Suspended->Active,pekko-echo>sniffer:sent,sniffer>pekko-echo:posted,sniffer>pekko-echo:received",
          "member=INFORM"
        ).mkString(" ")
      )
    })
  }

  test("JADE のエージェントが、メインを介して JADE のコンテナーの間を移り、増える") {
    withJudge((pekko, got) => {
      val port = ContainerTools.joinPort(pekko)
      val controller = classOf[JadeControllerAgent].getName
      Using.resources(
        JadeProcesses.jadeResource(
          JadeProcesses.startJadeContainer(port, s"controller:$controller")
        ),
        JadeProcesses.jadeResource(
          JadeProcesses.startJadeContainer(
            port,
            s"idle:${classOf[JadeEchoAgent].getName}"
          )
        )
      )((_, _) => {
        assertEquals(
          Await.result(got.future, 90.seconds),
          Seq(
            "create=INFORM,here",
            "move=INFORM,moved=there,there",
            "back=moved=here,here",
            "clone=INFORM,cloned=there,there,here"
          ).mkString(" ")
        )
      })
    })
  }

  // 届いた通知を 1 つ受け取るエージェントです
  private def judge(got: Promise[String]): PekkoAgent =
    PekkoAgent(_ => {
      Behaviors.receiveMessage[AclMessage](message => {
        got.trySuccess(message.content)
        Behaviors.same
      })
    })

  private def withJudge(
      body: (PekkoPlatform, Promise[String]) => Unit
  ): Unit = {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("net"), port = Port.Any)
      )
    )(pekko => {
      val got = Promise[String]()
      ContainerTools.await(pekko.spawn(LocalName("judge"), judge(got)))
      body(pekko, got)
    })
  }

  // JADE のコンテナーでエージェントを起動して、judge に届いた通知を調べます
  private def judged(name: String, agent: Class[?])(
      check: (PekkoPlatform, Process, String) => Unit
  ): Unit = {
    withJudge((pekko, got) => {
      ContainerTools.await(
        pekko.spawn(LocalName("pekko-echo"), ContainerTools.echo)
      )
      val jade =
        JadeProcesses.startJadeContainer(
          ContainerTools.joinPort(pekko),
          s"$name:${agent.getName}"
        )
      Using.resource(JadeProcesses.jadeResource(jade))(_ => {
        check(pekko, jade, Await.result(got.future, 90.seconds))
      })
    })
  }
}
