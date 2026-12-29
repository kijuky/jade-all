package io.github.kijuky.jade.scaladsl

import io.github.kijuky.jade.scaladsl.TestClock.given
import jade.core.Agent
import jade.lang.acl.ACLMessage

import java.lang.reflect.Proxy
import scala.collection.mutable
import scala.concurrent.duration.*

/** 返信を待つ `ask` です。コンテナーは使わず、足した Behaviour をテストから動かします。 */
class AskSuite extends munit.FunSuite {

  private def question(): ACLMessage =
    Message(Performative.Request, Seq(Aid.global("echo@test")), "hello")

  /** 送ったメッセージを溜めるエージェントです。 */
  private class Asking {
    val agent: JadeAgent = JadeAgent(ScalaAgent(()))
    val sent: mutable.Buffer[ACLMessage] = mutable.Buffer.empty

    private val toolkit = classOf[Agent].getDeclaredField("myToolkit")
    toolkit.setAccessible(true)
    toolkit.set(
      agent,
      Proxy.newProxyInstance(
        toolkit.getType.getClassLoader,
        Array(toolkit.getType),
        (_, method, arguments) => {
          if (method.getName == "handleSend")
            arguments.head match {
              case message: ACLMessage => sent += message
            }
          None.orNull
        }
      )
    )
  }

  test("足した Behaviour が動いたときに送る") {
    val asking = Asking()
    given JadeAgent = asking.agent

    val asked = ask(question(), 10.seconds)(_ => ())
    assertEquals(asking.sent.map(_.content).toSeq, Seq.empty)
    asked.actionWrapper()
    assertEquals(asking.sent.map(_.content).toSeq, Seq(Some("hello")))
  }

  test("同じメッセージで 2 回尋ねても、返信を取り違えない") {
    val asking = Asking()
    given JadeAgent = asking.agent
    val message = question()
    val replies = mutable.Buffer.empty[(String, Option[String])]

    val first =
      ask(message, 10.seconds)(reply => {
        replies += "first" -> reply.flatMap(_.content)
      })
    val second =
      ask(message, 10.seconds)(reply => {
        replies += "second" -> reply.flatMap(_.content)
      })
    first.actionWrapper()
    second.actionWrapper()
    // 後に送ったほうから返信します
    asking.sent.reverse.zip(Seq("to second", "to first")).foreach({
      case (request, content) =>
        asking.agent.postMessage(request.reply(Performative.Inform, content))
    })
    first.actionWrapper()
    second.actionWrapper()

    assertEquals(
      replies.toSeq,
      Seq("first" -> Some("to first"), "second" -> Some("to second"))
    )
    assertEquals(Option(message.getReplyWith), None)
  }

  test("reply-with を付けたメッセージは、そのまま使う") {
    val asking = Asking()
    given JadeAgent = asking.agent
    val message = question()
    message.setReplyWith("r1")

    ask(message, 10.seconds)(_ => ()).actionWrapper()
    assertEquals(asking.sent.map(_.getReplyWith).toSeq, Seq("r1"))
  }

  test("時間切れは、送ったときから数える") {
    val asking = Asking()
    given JadeAgent = asking.agent
    val replies = mutable.Buffer.empty[Option[ACLMessage]]

    val asked = ask(question(), 100.millis)(replies += _)
    // ほかの Behaviour が長く動いて、送るのが遅れたことにします
    Thread.sleep(200)
    asked.actionWrapper()
    assertEquals(replies.toSeq, Seq.empty)
    Thread.sleep(200)
    asked.actionWrapper()
    assertEquals(replies.toSeq, Seq(None))
  }
}
