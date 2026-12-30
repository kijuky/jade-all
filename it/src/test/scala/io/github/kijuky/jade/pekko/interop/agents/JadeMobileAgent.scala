package io.github.kijuky.jade.pekko.interop.agents

import jade.core.AID
import jade.core.Agent
import jade.core.ContainerID
import jade.core.behaviours.CyclicBehaviour
import jade.lang.acl.ACLMessage

/** 移ったり増えたりしたら、居るコンテナーを judge に通知します。`go:` の後ろのコンテナーへは、自分で移ります。 */
class JadeMobileAgent extends Agent {

  override def setup(): Unit = {
    addBehaviour(Listening())
  }

  override protected def afterMove(): Unit = {
    tell("moved")
  }

  override protected def afterClone(): Unit = {
    tell("cloned")
  }

  private def tell(what: String): Unit = {
    val message = ACLMessage(ACLMessage.INFORM)
    message.addReceiver(AID("controller", AID.ISLOCALNAME))
    message.setContent(s"$what=${here().getName}")
    send(message)
  }

  // 移動のときにシリアライズするので、無名のクラスにしません
  private final class Listening extends CyclicBehaviour {
    override def action(): Unit = {
      Option(receive()).fold(block())(message => {
        val content = message.getContent
        if (content.startsWith("go:")) {
          val id = ContainerID()
          id.setName(content.drop(3))
          doMove(id)
        } else {
          val reply = message.createReply()
          reply.setPerformative(ACLMessage.INFORM)
          reply.setContent(here().getName)
          send(reply)
        }
      })
    }
  }
}
