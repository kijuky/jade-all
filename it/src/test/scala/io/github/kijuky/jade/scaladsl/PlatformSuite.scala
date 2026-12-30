package io.github.kijuky.jade.scaladsl

import io.github.kijuky.jade.pekko.cluster.JadeTools
import io.github.kijuky.jade.scaladsl.TestClock.given

import java.net.ServerSocket
import java.nio.file.Files
import java.util.logging.Level
import java.util.logging.Logger
import scala.collection.mutable
import scala.concurrent.Await
import scala.concurrent.Promise
import scala.concurrent.duration.*
import scala.util.Using

val echoAgent =
  ScalaAgent {
    register(Service("echo", self.getLocalName))
    answer { case message @ Performative.Request(content) =>
      val prefix = argument("prefix").getOrElse("")
      message.reply(Performative.Inform, s"$prefix$content")
    }
  }

/** クラス名で起動するときの形です。 */
class EchoJadeAgent extends JadeAgent(echoAgent)

/** DF で echo を `expected` 件見つけるまで探して、見つけた順によらず全部に 1 回ずつ尋ねます。 */
def askingAgent(expected: Int, result: Promise[Set[String]]): ScalaAgent =
  ScalaAgent {
    val replies = mutable.Set.empty[String]
    // ほかのエージェントの登録は、いつ終わるか分かりません
    def searchAndAsk(): Unit = {
      after(10.millis) {
        val receivers = search("echo")
        if (receivers.size < expected) searchAndAsk()
        else {
          receivers.foreach(receiver => {
            val request = Message(Performative.Request, Seq(receiver), "hello")
            ask(request, 10.seconds)(reply => {
              replies ++= reply.flatMap(_.content)
              if (replies.size == receivers.size) result.success(replies.toSet)
            })
          })
        }
      }
    }
    searchAndAsk()
  }

/** 返事をしない相手（自分）に尋ねます。 */
def unansweredAgent(result: Promise[Option[String]]): ScalaAgent =
  ScalaAgent {
    // 自分宛てに送って受け取るだけで、返信はしません
    onMessage { case Performative.Inform(_) => () }
    oneShot {
      val request =
        Message(Performative.Inform, Seq(self.getAID), "no one answers")
      ask(request, 100.millis)(reply => {
        result.success(reply.flatMap(_.content))
      })
    }
  }

class PlatformSuite extends munit.FunSuite {

  private def freePort: Int =
    Using.resource(ServerSocket(0))(_.getLocalPort)

  test("エージェント同士が DF で相手を見つけて通信する") {
    // JADE は起動と終了をログに出すので、テストの間は止めます
    Logger.getLogger("").setLevel(Level.OFF)
    JadeTools.awaitClosed()
    Using.resource(Platform.start(freePort, Files.createTempDirectory("jade")))(
      platform => {
        // 同じ定義から 2 つ起動し、クラス名でも起動します
        platform.start("echo1", echoAgent, "prefix=1:")
        platform.start("echo2", echoAgent, "prefix=2:")
        platform.startClass[EchoJadeAgent]("echo3", "prefix=3:")
        val answered = Promise[Set[String]]()
        platform.start("asking", askingAgent(3, answered))
        assertEquals(
          Await.result(answered.future, 30.seconds),
          Set("1:hello", "2:hello", "3:hello")
        )

        val unanswered = Promise[Option[String]]()
        platform.start("unanswered", unansweredAgent(unanswered))
        assertEquals(Await.result(unanswered.future, 30.seconds), None)
      }
    )
  }
}
