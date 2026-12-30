package io.github.kijuky.jade.pekko.interop

import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.scaladsl.*
import io.github.kijuky.jade.scaladsl.Performative as JadePerformative
import jade.core.AID

import java.nio.file.Files
import java.nio.file.Path
import scala.concurrent.duration.*

// 別の JVM の JADE が、クラス名で起動するエージェントです

private val jadeEcho: ScalaAgent =
  ScalaAgent {
    register(Service("echo", "jade-echo"))
    answer { case message @ JadePerformative.Request(content) =>
      message.reply(JadePerformative.Inform, s"jade:$content")
    }
  }

class JadeEchoAgent extends JadeAgent(jadeEcho)

/** 引数のファイルを作ります。`-agents` の後ろに置くと、前のエージェントがそろったことが分かります。 */
private val jadeReady: ScalaAgent =
  ScalaAgent {
    oneShot {
      Files.createFile(Path.of(arguments.head.toString))
      ()
    }
  }

class JadeReadyAgent extends JadeAgent(jadeReady)

/** 引数のエージェントに尋ね、返事の内容を judge に通知します。 */
private val jadeReporter: ScalaAgent =
  ScalaAgent {
    oneShot {
      val peer = AID(arguments.head.toString, AID.ISLOCALNAME)
      val request = Message(JadePerformative.Request, Seq(peer), "こんにちは")
      ask(request, 10.seconds)(reply => {
        val answered = reply.flatMap(_.content).getOrElse("no reply")
        val judge = AID("judge", AID.ISLOCALNAME)
        send(Message(JadePerformative.Inform, Seq(judge), answered))
      })
    }
  }

class JadeReporterAgent extends JadeAgent(jadeReporter)

/** DF で echo のサービスを探し、見つけた名前を judge に通知します。 */
private val jadeSearcher: ScalaAgent =
  ScalaAgent {
    after(1.second) {
      val found = search("echo").map(_.getLocalName).sorted.mkString(",")
      val judge = AID("judge", AID.ISLOCALNAME)
      send(Message(JadePerformative.Inform, Seq(judge), found))
    }
  }

class JadeSearcherAgent extends JadeAgent(jadeSearcher)

/** 引数のエージェントに、1 から引数の数までの番号を、続けて送ります。送信が溜まるので、JADE はまとめて送ります。 */
private val jadeFlooder: ScalaAgent =
  ScalaAgent {
    oneShot {
      val peer = AID(arguments.head.toString, AID.ISLOCALNAME)
      (1 to arguments(1).toString.toInt).foreach(number => {
        send(Message(JadePerformative.Inform, Seq(peer), number.toString))
      })
    }
  }

class JadeFlooderAgent extends JadeAgent(jadeFlooder)
