package io.github.kijuky.jade.scaladsl

import io.github.kijuky.jade.scaladsl.TestClock.given
import jade.lang.acl.ACLMessage

import scala.collection.mutable
import scala.concurrent.duration.*

/** どの Behaviour も待っていないメッセージです。コンテナーは使わず、足した Behaviour をテストから動かします。 */
class UnhandledSuite extends munit.FunSuite {

  private class Receiver {
    val agent: JadeAgent = JadeAgent(ScalaAgent(()))
    val unhandled: mutable.Buffer[String] = mutable.Buffer.empty

    def post(performative: Performative, content: String): Unit =
      agent.postMessage(Message(performative).withContent(content))
  }

  test("どの onMessage も受け付けないメッセージだけを渡す") {
    val receiver = Receiver()
    given JadeAgent = receiver.agent
    val handled = mutable.Buffer.empty[String]

    // 先に動いても、ほかが待つメッセージは取りません
    val rest = onUnhandled(receiver.unhandled ++= _.content)
    val requests =
      onMessage { case Performative.Request(content) => handled += content }
    val informs =
      onMessage { case Performative.Inform(content) => handled += content }
    receiver.post(Performative.Request, "request")
    receiver.post(Performative.Agree, "agree")
    receiver.post(Performative.Inform, "inform")
    Seq(rest, rest, requests, informs).foreach(_.actionWrapper())

    assertEquals(receiver.unhandled.toSeq, Seq("agree"))
    assertEquals(handled.toSeq, Seq("request", "inform"))
    assertEquals(receiver.agent.getCurQueueSize, 0)
  }

  test("ask が待つ返信は渡さず、待つのをやめた後に届いた返信は渡す") {
    val receiver = Receiver()
    given JadeAgent = receiver.agent
    val request = Message(Performative.Request).withContent("hello")
    request.setReplyWith("r1")
    val replies = mutable.Buffer.empty[String]

    val rest = onUnhandled(receiver.unhandled ++= _.content)
    val asked =
      ask(request, 10.seconds)(reply => {
        replies ++= reply.flatMap(_.content)
      })
    receiver.agent.postMessage(request.reply(Performative.Inform, "in time"))
    rest.actionWrapper()
    asked.actionWrapper()
    assertEquals(replies.toSeq, Seq("in time"))
    assertEquals(receiver.unhandled.toSeq, Seq.empty)

    // JADE は、終わった Behaviour を外します
    receiver.agent.removeBehaviour(asked)
    receiver.agent.postMessage(request.reply(Performative.Inform, "late"))
    rest.actionWrapper()
    assertEquals(receiver.unhandled.toSeq, Seq("late"))
  }

  test("外した onMessage が受け付けていたメッセージも渡す") {
    val receiver = Receiver()
    given JadeAgent = receiver.agent

    val rest = onUnhandled(receiver.unhandled ++= _.content)
    val requests = onMessage { case Performative.Request(_) => () }
    receiver.agent.removeBehaviour(requests)
    receiver.post(Performative.Request, "removed")
    rest.actionWrapper()
    assertEquals(receiver.unhandled.toSeq, Seq("removed"))

    receiver.agent.addBehaviour(requests)
    receiver.post(Performative.Request, "added again")
    rest.actionWrapper()
    assertEquals(receiver.unhandled.toSeq, Seq("removed"))
  }
}
