package io.github.kijuky.jade.pekko.interop.agents

import io.github.kijuky.jade.pekko.interop.JadeEchoAgent
import io.github.kijuky.jade.pekko.interop.JadeRequests
import jade.content.lang.sl.SLCodec
import jade.content.onto.basic.Done
import jade.core.AID
import jade.core.ContainerID
import jade.core.behaviours.OneShotBehaviour
import jade.domain.FIPAAgentManagement.AMSAgentDescription
import jade.domain.JADEAgentManagement.CreateAgent
import jade.domain.JADEAgentManagement.DebugOn
import jade.domain.JADEAgentManagement.SniffOff
import jade.domain.JADEAgentManagement.SniffOn
import jade.domain.introspection.ChangedAgentState
import jade.domain.introspection.Event
import jade.domain.introspection.IntrospectionOntology
import jade.domain.introspection.Occurred
import jade.domain.introspection.PostedMessage
import jade.domain.introspection.ReceivedMessage
import jade.domain.introspection.SentMessage
import jade.domain.introspection.StartNotify
import jade.lang.acl.ACLCodec
import jade.lang.acl.ACLMessage
import jade.lang.acl.MessageTemplate
import jade.lang.acl.StringACLCodec

import scala.annotation.tailrec

/** Sniffer と Introspector と同じように、エージェントの観測を AMS に依頼して、届いたイベントを judge に通知します。
  *
  * 引数で、メインコンテナーに居る、観測する相手の名前を変えられます。
  */
class JadeSnifferAgent extends JadeRequests {

  // 観測した通信の、引用符を含む中身です
  private val Said = "say \"hi\""

  override def setup(): Unit = {
    registerManagement()
    getContentManager.registerLanguage(SLCodec(), "fipa-sl0")
    getContentManager.registerOntology(IntrospectionOntology.getInstance())
    addBehaviour(new OneShotBehaviour(this) {
      override def action(): Unit = {
        val report = ACLMessage(ACLMessage.INFORM)
        report.addReceiver(AID("judge", AID.ISLOCALNAME))
        val created = create("watched", classOf[JadeEchoAgent].getName)
        val echo =
          Option(getArguments)
            .flatMap(_.headOption)
            .fold("pekko-echo")(_.toString)
        report.setContent(
          Seq(
            sniff(echo),
            sniff(created),
            debug(echo),
            debugMember(created)
          ).mkString(" ")
        )
        send(report)
      }
    })
  }

  private def create(name: String, className: String): String = {
    val create = CreateAgent()
    create.setAgentName(name)
    create.setClassName(className)
    val container = ContainerID()
    container.setName(getContainerController.getContainerName)
    create.setContainer(container)
    perform(create)
    say(name)
    name
  }

  // 観測して、話しかけ、送受信の通知を受けてから、やめます
  private def sniff(name: String): String = {
    val on = SniffOn()
    on.setSniffer(getAID)
    on.addSniffedAgents(AID(name, AID.ISLOCALNAME))
    val done = request(on)
    awaitStart()
    say(name)
    val events = await(Set(s"sniffer>$name:posted", s"$name>sniffer:sent"))
    val off = SniffOff()
    off.setSniffer(getAID)
    off.addSniffedAgents(AID(name, AID.ISLOCALNAME))
    s"sniff=$done,$events,${request(off)}"
  }

  private def debug(name: String): String = {
    val done = startDebug(name)
    state(name, AMSAgentDescription.SUSPENDED)
    val suspended = await(Set("Active->Suspended"))
    state(name, AMSAgentDescription.ACTIVE)
    val resumed = await(Set("Suspended->Active"))
    say(name)
    val events =
      await(
        Set(
          s"sniffer>$name:posted",
          s"sniffer>$name:received",
          s"$name>sniffer:sent"
        )
      )
    s"debug=$done,$suspended,$resumed,$events"
  }

  // JADE のコンテナーに居る相手は、そのコンテナーが通知を始めます
  private def debugMember(name: String): String =
    s"member=${startDebug(name)}"

  private def startDebug(name: String): String = {
    val on = DebugOn()
    on.setDebugger(getAID)
    on.addDebuggedAgents(AID(name, AID.ISLOCALNAME))
    val done = request(on)
    awaitStart()
    done
  }

  // 目当てのイベントがそろうまで読みます。ほかのイベントは読み飛ばします
  private def await(wanted: Set[String]): String = {
    @tailrec
    def read(left: Set[String]): Unit =
      if (left.nonEmpty) read(left - describe(next()))
    read(wanted)
    wanted.toSeq.sorted.mkString(",")
  }

  private def say(name: String): Unit = {
    val message = ACLMessage(ACLMessage.REQUEST)
    message.addReceiver(AID(name, AID.ISLOCALNAME))
    message.setContent(Said)
    send(message)
    answer(name, 10000).getOrElse(sys.error(s"$name does not answer"))
    ()
  }

  private def awaitStart(): Unit = {
    val message = receiveFrom(s"$getName-control")
    getContentManager.extractContent(message) match {
      case done: Done =>
        done.getAction match {
          case action: jade.content.onto.basic.Action
              if action.getAction.isInstanceOf[StartNotify] =>
          case other => sys.error(s"not a start-notify: $other")
        }
      case other => sys.error(s"not done: $other")
    }
  }

  private def receiveFrom(conversation: String): ACLMessage = {
    val template = MessageTemplate.MatchConversationId(conversation)
    Option(blockingReceive(template, 10000))
      .getOrElse(sys.error(s"nothing in $conversation"))
  }

  private def next(): Event =
    getContentManager.extractContent(receiveFrom(s"$getName-event")) match {
      case occurred: Occurred => occurred.getWhat.getWhat
      case other              => sys.error(s"not an event: $other")
    }

  // 通信のイベントは、向きと、中身が読めたかどうかを添えます
  private def describe(event: Event): String = {
    def carried(payload: String): String = {
      val read =
        StringACLCodec().decode(
          payload.getBytes(ACLCodec.DEFAULT_CHARSET),
          ACLCodec.DEFAULT_CHARSET
        )
      if (read.getContent.contains("hi")) "" else s"(${read.getContent})"
    }
    event match {
      case sent: SentMessage =>
        val way = s"${sent.getSender.getLocalName}>"
        s"$way${sent.getReceiver.getLocalName}${carried(sent.getMessage.getPayload)}:sent"
      case posted: PostedMessage =>
        val way = s"${posted.getSender.getLocalName}>"
        s"$way${posted.getReceiver.getLocalName}${carried(posted.getMessage.getPayload)}:posted"
      case received: ReceivedMessage =>
        val way = s"${received.getSender.getLocalName}>"
        s"$way${received.getReceiver.getLocalName}:received"
      case changed: ChangedAgentState =>
        s"${changed.getFrom.getName}->${changed.getTo.getName}"
      case other => other.getName
    }
  }
}
