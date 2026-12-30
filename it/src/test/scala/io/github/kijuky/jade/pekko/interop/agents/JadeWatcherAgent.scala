package io.github.kijuky.jade.pekko.interop.agents

import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.pekko.EchoProvider
import io.github.kijuky.jade.pekko.interop.JadeEchoAgent
import io.github.kijuky.jade.pekko.interop.JadeRequests
import jade.content.lang.sl.SLCodec
import jade.core.AID
import jade.core.ContainerID
import jade.core.behaviours.OneShotBehaviour
import jade.domain.FIPAAgentManagement.AMSAgentDescription
import jade.domain.JADEAgentManagement.CreateAgent
import jade.domain.JADEAgentManagement.InstallMTP
import jade.domain.JADEAgentManagement.KillAgent
import jade.domain.JADEAgentManagement.UninstallMTP
import jade.domain.introspection.AddedContainer
import jade.domain.introspection.AddedMTP
import jade.domain.introspection.BornAgent
import jade.domain.introspection.DeadAgent
import jade.domain.introspection.Event
import jade.domain.introspection.IntrospectionOntology
import jade.domain.introspection.Occurred
import jade.domain.introspection.PlatformDescription
import jade.domain.introspection.RemovedMTP
import jade.domain.introspection.ResumedAgent
import jade.domain.introspection.SuspendedAgent
import jade.lang.acl.ACLMessage
import jade.lang.acl.MessageTemplate

import java.net.ServerSocket
import scala.annotation.tailrec
import scala.util.Using

/** RMA と同じように AMS を購読して、届いたイベントを judge に通知します。
  *
  * 引数で、メインコンテナーに作るエージェントのクラス名を変えられます。
  */
class JadeWatcherAgent extends JadeRequests {

  override def setup(): Unit = {
    registerManagement()
    getContentManager.registerOntology(IntrospectionOntology.getInstance())
    getContentManager.registerLanguage(SLCodec(), "fipa-sl0")
    addBehaviour(new OneShotBehaviour(this) {
      override def action(): Unit = {
        subscribe()
        val report = ACLMessage(ACLMessage.INFORM)
        report.addReceiver(AID("judge", AID.ISLOCALNAME))
        report.setContent(Seq(snapshot, onMain, onMember, mtp).mkString(" "))
        send(report)
      }
    })
  }

  private def subscribe(): Unit = {
    val message = ACLMessage(ACLMessage.SUBSCRIBE)
    message.addReceiver(getAMS)
    message.setLanguage("fipa-sl0")
    message.setOntology(IntrospectionOntology.NAME)
    message.setReplyWith("tool-subscription")
    message.setContent("platform-events")
    send(message)
  }

  private def container(name: String): ContainerID = {
    val id = ContainerID()
    id.setName(name)
    id
  }

  // 購読を始めたときの姿は、プラットフォームの説明で終わります
  private def snapshot: String = {
    val events = until(_.isInstanceOf[PlatformDescription])
    val containers =
      events.collect({ case found: AddedContainer =>
        found.getContainer.getName
      })
    val born =
      events.collect({ case found: BornAgent => found.getAgent.getLocalName })
    val mtps = events.count(_.isInstanceOf[AddedMTP])
    s"first=${events.head.getName} containers=${containers.mkString(",")} " +
      s"mtps=$mtps born=${born.sorted.mkString(",")}"
  }

  private def onMain: String =
    lifecycle(
      "made",
      Option(getArguments)
        .flatMap(_.headOption)
        .fold(classOf[EchoProvider].getName)(_.toString),
      ContainerName.Main
    )

  private def onMember: String =
    lifecycle(
      "remote",
      classOf[JadeEchoAgent].getName,
      getContainerController.getContainerName
    )

  // 作って、止めて、再開して、終了させ、そのつどイベントが届くのを待ちます
  private def lifecycle(name: String, className: String, on: String): String = {
    val create = CreateAgent()
    create.setAgentName(name)
    create.setClassName(className)
    create.addArguments("x")
    create.setContainer(container(on))
    perform(create)
    val born =
      until(_.isInstanceOf[BornAgent]).collect({ case found: BornAgent =>
        s"${found.getAgent.getLocalName}@${found.getWhere.getName}"
      })
    // JADE は起動の途中で止めると終了させるので、返事を受けてから止めます
    greet(name)
    answer(name, 10000)
    state(name, AMSAgentDescription.SUSPENDED)
    val suspended = until(_.isInstanceOf[SuspendedAgent]).last.getName
    state(name, AMSAgentDescription.ACTIVE)
    val resumed = until(_.isInstanceOf[ResumedAgent]).last.getName
    val kill = KillAgent()
    kill.setAgent(AID(name, AID.ISLOCALNAME))
    perform(kill)
    val dead = until(_.isInstanceOf[DeadAgent]).last.getName
    s"${born.mkString(",")},$suspended,$resumed,$dead"
  }

  private def mtp: String = {
    val port = Using.resource(ServerSocket(0))(_.getLocalPort)
    val address = s"http://127.0.0.1:$port/acc"
    val on = getContainerController.getContainerName
    val install = InstallMTP()
    install.setContainer(container(on))
    install.setAddress(address)
    install.setClassName("jade.mtp.http.MessageTransportProtocol")
    perform(install)
    val added = until(_.isInstanceOf[AddedMTP]).last.getName
    val uninstall = UninstallMTP()
    uninstall.setContainer(container(on))
    uninstall.setAddress(address)
    perform(uninstall)
    s"$added,${until(_.isInstanceOf[RemovedMTP]).last.getName}"
  }

  // 目当てのイベントが届くまで、順に受け取ります
  private def until(wanted: Event => Boolean): Vector[Event] = {
    val template = MessageTemplate.MatchInReplyTo("tool-subscription")
    @tailrec
    def next(found: Vector[Event]): Vector[Event] = {
      val message =
        Option(blockingReceive(template, 10000))
          .getOrElse(sys.error(s"no event after ${found.map(_.getName)}"))
      val event =
        getContentManager.extractContent(message) match {
          case occurred: Occurred => occurred.getWhat.getWhat
          case other              => sys.error(s"not an event: $other")
        }
      if (wanted(event)) found :+ event else next(found :+ event)
    }
    next(Vector.empty)
  }
}
