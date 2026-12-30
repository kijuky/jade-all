package io.github.kijuky.jade.pekko.interop

import jade.content.AgentAction
import jade.content.lang.sl.SLCodec
import jade.content.onto.basic.Action
import jade.core.AID
import jade.core.Agent
import jade.domain.AMSService
import jade.domain.FIPAAgentManagement.AMSAgentDescription
import jade.domain.JADEAgentManagement.JADEManagementOntology
import jade.lang.acl.ACLMessage
import jade.lang.acl.MessageTemplate

import java.util.UUID

/** AMS への依頼と、エージェントへの問い合わせの、テストで共通の部分です。 */
trait JadeRequests extends Agent {

  protected def registerManagement(): Unit = {
    getContentManager.registerLanguage(SLCodec())
    getContentManager.registerOntology(JADEManagementOntology.getInstance())
  }

  protected def state(name: String, value: String): Unit = {
    val description = AMSAgentDescription()
    description.setName(AID(name, AID.ISLOCALNAME))
    description.setState(value)
    AMSService.modify(this, description)
  }

  /** 管理の操作を依頼して、応答を待ちます。 */
  protected def perform(action: AgentAction): Option[ACLMessage] = {
    val message = ACLMessage(ACLMessage.REQUEST)
    message.addReceiver(getAMS)
    message.setLanguage(SLCodec().getName)
    message.setOntology(JADEManagementOntology.getInstance().getName)
    getContentManager.fillContent(message, Action(getAMS, action))
    // 届けられなかった通知も AMS から来るので、会話の ID で返事を選びます
    val conversation = UUID.randomUUID().toString
    message.setConversationId(conversation)
    send(message)
    Option(
      blockingReceive(MessageTemplate.MatchConversationId(conversation), 10000)
    )
  }

  /** 応答の種類だけを返します。 */
  protected def request(action: AgentAction): String =
    perform(action).fold("none")(found => {
      ACLMessage.getPerformative(found.getPerformative)
    })

  protected def greet(name: String): Unit = {
    val message = ACLMessage(ACLMessage.REQUEST)
    message.addReceiver(AID(name, AID.ISLOCALNAME))
    message.setContent("hi")
    send(message)
  }

  protected def answer(name: String, timeout: Long): Option[String] = {
    val from =
      MessageTemplate.and(
        MessageTemplate.MatchSender(AID(name, AID.ISLOCALNAME)),
        MessageTemplate.MatchPerformative(ACLMessage.INFORM)
      )
    Option(blockingReceive(from, timeout)).map(_.getContent)
  }
}
