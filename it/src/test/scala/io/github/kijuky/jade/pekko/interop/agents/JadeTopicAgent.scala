package io.github.kijuky.jade.pekko.interop.agents

import jade.core.AID
import jade.core.Agent
import jade.core.behaviours.CyclicBehaviour
import jade.core.messaging.TopicManagementHelper
import jade.lang.acl.ACLMessage

/** トピック `news.*` に登録し、受け取った内容を judge に通知します。`publish 名前 内容` を頼まれると配信します。 */
class JadeTopicAgent extends Agent {

  private def helper: TopicManagementHelper =
    getHelper(TopicManagementHelper.SERVICE_NAME)
      .asInstanceOf[TopicManagementHelper]

  private def tell(content: String): Unit = {
    val report = ACLMessage(ACLMessage.INFORM)
    report.addReceiver(AID("judge", AID.ISLOCALNAME))
    report.setContent(content)
    send(report)
  }

  override protected def setup(): Unit = {
    helper.register(helper.createTopic("news.*"))
    tell(s"$getLocalName:ready")
    addBehaviour(Listening())
  }

  private class Listening extends CyclicBehaviour {
    override def action(): Unit = {
      Option(receive()).fold(block())(message => {
        message.getContent match {
          case s"publish $topic $content" =>
            val published = ACLMessage(ACLMessage.INFORM)
            published.addReceiver(helper.createTopic(topic))
            published.setContent(content)
            send(published)
          case content => tell(s"$getLocalName:$content")
        }
      })
    }
  }
}
