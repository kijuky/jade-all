package io.github.kijuky.jade.pekko.interop.agents

import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.pekko.interop.JadeRequests
import jade.content.AgentAction
import jade.content.lang.sl.SLCodec
import jade.content.onto.basic.Action
import jade.content.onto.basic.Result
import jade.core.AID
import jade.core.ContainerID
import jade.core.behaviours.OneShotBehaviour
import jade.domain.JADEAgentManagement.CreateAgent
import jade.domain.JADEAgentManagement.QueryPlatformLocationsAction
import jade.domain.mobility.CloneAction
import jade.domain.mobility.MobileAgentDescription
import jade.domain.mobility.MobilityOntology
import jade.domain.mobility.MoveAction
import jade.lang.acl.ACLMessage
import jade.lang.acl.MessageTemplate

import scala.annotation.tailrec

/** エージェントを作って、コンテナーの間で移し、増やして、その結果を judge に通知します。 */
class JadeControllerAgent extends JadeRequests {

  override def setup(): Unit = {
    registerManagement()
    getContentManager.registerLanguage(SLCodec(), "fipa-sl0")
    getContentManager.registerOntology(MobilityOntology.getInstance())
    addBehaviour(new OneShotBehaviour(this) {
      override def action(): Unit = {
        val report = ACLMessage(ACLMessage.INFORM)
        report.addReceiver(AID("judge", AID.ISLOCALNAME))
        val other = otherContainer(20)
        val results = Seq(create, move(other), back, copy(other)).mkString(" ")
        // コンテナーの番号は参加した順で決まるので、自分と相手に言い換えます
        report.setContent(results.replace(own, "here").replace(other, "there"))
        send(report)
      }
    })
  }

  private def own: String =
    getContainerController.getContainerName

  private def container(name: String): ContainerID = {
    val id = ContainerID()
    id.setName(name)
    id
  }

  // 移し先のコンテナーが参加するまで待ちます
  @tailrec
  private def otherContainer(tries: Int): String = {
    val names =
      perform(QueryPlatformLocationsAction()).toSeq.flatMap(reply => {
        getContentManager.extractContent(reply) match {
          case result: Result =>
            (0 until result.getItems.size()).map(index => {
              result.getItems.get(index).asInstanceOf[ContainerID].getName
            })
          case _ => Nil
        }
      })
    // getOrElse の中で呼ぶと末尾再帰にならないので、match で分けます
    val main = ContainerName.Main
    names.find(name => name != own && name != main) match {
      case Some(found) => found
      case None        =>
        require(tries > 0, "no other container")
        doWait(500)
        otherContainer(tries - 1)
    }
  }

  private def create: String = {
    val create = CreateAgent()
    create.setAgentName("mobile")
    create.setClassName(classOf[JadeMobileAgent].getName)
    create.setContainer(container(own))
    s"create=${request(create)},${ask("mobile")}"
  }

  private def description(on: String): MobileAgentDescription = {
    val description = MobileAgentDescription()
    description.setName(AID("mobile", AID.ISLOCALNAME))
    description.setDestination(container(on))
    description
  }

  private def move(to: String): String = {
    val move = MoveAction()
    move.setMobileAgentDescription(description(to))
    val done = mobility(move)
    s"move=$done,${told()},${ask("mobile")}"
  }

  private def back: String = {
    say("mobile", s"go:$own")
    s"back=${told()},${ask("mobile")}"
  }

  private def copy(to: String): String = {
    val clone = CloneAction()
    clone.setMobileAgentDescription(description(to))
    clone.setNewName("copy")
    val done = mobility(clone)
    s"clone=$done,${told()},${ask("copy")},${ask("mobile")}"
  }

  private def mobility(action: AgentAction): String = {
    val message = ACLMessage(ACLMessage.REQUEST)
    message.addReceiver(getAMS)
    message.setLanguage(SLCodec().getName)
    message.setOntology(MobilityOntology.NAME)
    message.setConversationId("mobility")
    getContentManager.fillContent(message, Action(getAMS, action))
    send(message)
    val template = MessageTemplate.MatchConversationId("mobility")
    Option(blockingReceive(template, 10000)).fold("none")(reply => {
      ACLMessage.getPerformative(reply.getPerformative)
    })
  }

  private def say(name: String, content: String): Unit = {
    val message = ACLMessage(ACLMessage.REQUEST)
    message.addReceiver(AID(name, AID.ISLOCALNAME))
    message.setContent(content)
    send(message)
  }

  private def ask(name: String): String = {
    say(name, "where")
    answer(name, 10000).getOrElse("none")
  }

  private def told(): String = {
    val template =
      MessageTemplate.or(
        MessageTemplate.MatchSender(AID("mobile", AID.ISLOCALNAME)),
        MessageTemplate.MatchSender(AID("copy", AID.ISLOCALNAME))
      )
    Option(blockingReceive(template, 10000)).fold("none")(_.getContent)
  }
}
