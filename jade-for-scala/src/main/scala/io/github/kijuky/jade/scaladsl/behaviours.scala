package io.github.kijuky.jade.scaladsl

import jade.core.behaviours.Behaviour
import jade.core.behaviours.CyclicBehaviour
import jade.core.behaviours.DataStore
import jade.core.behaviours.OneShotBehaviour
import jade.core.behaviours.TickerBehaviour
import jade.core.behaviours.WakerBehaviour
import jade.lang.acl.ACLMessage
import jade.lang.acl.MessageTemplate
import jade.proto.states.MsgReceiver

import java.time.Clock
import java.util.UUID
import scala.concurrent.duration.FiniteDuration

// ScalaAgent の中で使う関数です。足した Behaviour は戻り値で受け取れるので、removeBehaviour に渡せます

/** 実行中のエージェントです。 */
def self(using agent: JadeAgent): JadeAgent =
  agent

def send(message: ACLMessage)(using agent: JadeAgent): Unit = {
  agent.send(message)
}

/** `handler` が受け付けるメッセージが届くたびに呼びます。
  *
  * 受け付けないメッセージは、ほかの Behaviour が受け取れるように、キューに残します。どれも受け取らないメッセージは溜まり続けるので、
  * [[onUnhandled]] で処理するか捨てます。
  */
def onMessage(
    handler: PartialFunction[ACLMessage, Unit]
)(using agent: JadeAgent): Behaviour = {
  val template = Template.matching(handler.isDefinedAt)
  added(new CyclicBehaviour(agent) with Receiving {
    override def awaited: MessageTemplate = template
    override def action(): Unit = {
      receiveOrBlock(this, template)(handler)
    }
  })
}

/** どの `onMessage`、`answer`、`ask` も待っていないメッセージが届くたびに呼びます。捨てるには `onUnhandled(_ => ())` と書きます。
  *
  * 時間切れの後に届いた `ask` の返信も渡します。`addBehaviour` で足した JADE の Behaviour が待つメッセージは分からないので、
  * それより先に受け取ることがあります。
  */
def onUnhandled(
    handler: ACLMessage => Unit
)(using agent: JadeAgent): Behaviour =
  cyclic(receiveOrBlock(_, agent.unhandled)(handler))

private def receiveOrBlock(behaviour: Behaviour, template: MessageTemplate)(
    handler: ACLMessage => Unit
)(using agent: JadeAgent): Unit = {
  Option(agent.receive(template)).fold(behaviour.block())(handler)
}

/** `handler` が受け付けるメッセージに、返したメッセージを送り返します。 */
def answer(
    handler: PartialFunction[ACLMessage, ACLMessage]
)(using JadeAgent): Behaviour =
  onMessage(handler.andThen(send))

/** メッセージを送り、その返信を待ちます。時間内に返信が無ければ `None` を渡します。
  *
  * 送るのは、足した Behaviour が動いたときで、`timeout` もそこから数えます。`message` は書き換えず、コピーを送ります。
  */
def ask(message: ACLMessage, timeout: FiniteDuration)(
    onReply: Option[ACLMessage] => Unit
)(using agent: JadeAgent, clock: Clock): Behaviour = {
  val request = message.clone().asInstanceOf[ACLMessage]
  val replyWith =
    Option(request.getReplyWith).getOrElse(UUID.randomUUID().toString)
  request.setReplyWith(replyWith)
  // 送ったときに決め直します
  val deadline = MsgReceiver.INFINITE
  val template = Template.inReplyTo(replyWith)
  val store = DataStore()
  added(new ReplyReceiver(agent, template, deadline, store, replyWith) {
    override protected def handleMessage(reply: ACLMessage): Unit = {
      onReply(Option(reply))
    }
    override def onStart(): Unit = {
      send(request)
      setDeadline(clock.millis() + timeout.toMillis)
    }
  })
}

private class ReplyReceiver(
    agent: JadeAgent,
    override val awaited: MessageTemplate,
    deadline: Long,
    store: DataStore,
    replyWith: String
) extends MsgReceiver(agent, awaited, deadline, store, replyWith)
    with Receiving

def oneShot(body: => Unit)(using agent: JadeAgent): Behaviour =
  added(new OneShotBehaviour(agent) {
    override def action(): Unit = {
      body
    }
  })

def cyclic(body: Behaviour => Unit)(using agent: JadeAgent): Behaviour =
  added(new CyclicBehaviour(agent) {
    override def action(): Unit = {
      body(this)
    }
  })

def after(delay: FiniteDuration)(body: => Unit)(using
    agent: JadeAgent
): Behaviour =
  added(new WakerBehaviour(agent, delay.toMillis) {
    override protected def onWake(): Unit = {
      body
    }
  })

def every(interval: FiniteDuration)(body: => Unit)(using
    agent: JadeAgent
): Behaviour =
  added(new TickerBehaviour(agent, interval.toMillis) {
    override protected def onTick(): Unit = {
      body
    }
  })

private def added[B <: Behaviour](behaviour: B)(using agent: JadeAgent): B = {
  agent.addBehaviour(behaviour)
  behaviour
}
