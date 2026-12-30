package io.github.kijuky.jade.pekko.interop.agents

import jade.core.AID
import jade.core.Agent
import jade.core.behaviours.CyclicBehaviour
import jade.lang.acl.ACLMessage

/** 引数の名前とアドレスの相手に尋ねて、返事の内容を judge に通知します。
  *
  * 3 つ目の引数があれば、同じプラットフォームの judge でなく、相手と同じアドレスの、その名前のエージェントに通知します。
  */
class JadeForeignAsker extends Agent {

  override protected def setup(): Unit = {
    val arguments = getArguments.map(_.toString)
    val peer = foreign(arguments(0), arguments(1))
    val judge =
      arguments
        .lift(2)
        .fold(AID("judge", AID.ISLOCALNAME))(foreign(_, arguments(1)))
    val request = ACLMessage(ACLMessage.REQUEST)
    request.addReceiver(peer)
    request.setContent("hello")
    send(request)
    addBehaviour(Reporting(judge))
  }

  private def foreign(name: String, address: String): AID = {
    val id = AID(name, AID.ISGUID)
    id.addAddresses(address)
    id
  }

  private class Reporting(judge: AID) extends CyclicBehaviour {
    override def action(): Unit = {
      Option(receive()).fold(block())(reply => {
        val report = ACLMessage(ACLMessage.INFORM)
        report.addReceiver(judge)
        report.setContent(reply.getContent)
        send(report)
      })
    }
  }
}
