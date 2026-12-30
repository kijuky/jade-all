package io.github.kijuky.jade.pekko.interop.agents

import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.pekko.EchoProvider
import io.github.kijuky.jade.pekko.interop.JadeEchoAgent
import io.github.kijuky.jade.pekko.interop.JadeRequests
import io.github.kijuky.jade.scaladsl.*
import jade.content.AgentAction
import jade.content.onto.basic.Result
import jade.core.AID
import jade.core.ContainerID
import jade.core.behaviours.OneShotBehaviour
import jade.domain.AMSService
import jade.domain.FIPAAgentManagement.AMSAgentDescription
import jade.domain.FIPAAgentManagement.SearchConstraints
import jade.domain.JADEAgentManagement.CreateAgent
import jade.domain.JADEAgentManagement.InstallMTP
import jade.domain.JADEAgentManagement.KillAgent
import jade.domain.JADEAgentManagement.QueryAgentsOnLocation
import jade.domain.JADEAgentManagement.QueryPlatformLocationsAction
import jade.domain.JADEAgentManagement.ShutdownPlatform
import jade.domain.JADEAgentManagement.UninstallMTP
import jade.domain.JADEAgentManagement.WhereIsAgentAction
import jade.lang.acl.ACLMessage

import java.lang.Long as JLong
import java.net.ServerSocket
import scala.util.Using

/** JADE の管理の操作を、Pekko の AMS に依頼して、結果を judge に通知します。最後にプラットフォームを終了させます。 */
class JadeOperatorAgent extends JadeRequests {

  override def setup(): Unit = {
    registerManagement()
    addBehaviour(new OneShotBehaviour(this) {
      override def action(): Unit = {
        val report = ACLMessage(ACLMessage.INFORM)
        report.addReceiver(AID("judge", AID.ISLOCALNAME))
        report.setContent(
          Seq(locations, onMain, onMember, search, suspension, removal, mtp)
            .mkString(" ")
        )
        send(report)
        doWait(2000)
        request(ShutdownPlatform())
        ()
      }
    })
  }

  private def container(name: String): ContainerID = {
    val id = ContainerID()
    id.setName(name)
    id
  }

  private def own: String =
    getContainerController.getContainerName

  private def locations: String = {
    val names =
      values(QueryPlatformLocationsAction()).map({
        case found: ContainerID => found.getName
        case other              => other.toString
      })
    s"locations=${names.mkString(",")}"
  }

  private def onMain: String = {
    val created =
      // このコンテナーのクラスパスには Pekko のクラスが無いので、名前は文字列で渡します
      create(
        "made",
        classOf[EchoProvider].getName,
        "made",
        ContainerName.Main
      )
    val reply = ask("made", 10000)
    val where = WhereIsAgentAction()
    where.setAgentIdentifier(AID("made", AID.ISLOCALNAME))
    val at =
      values(where).headOption.fold("none")({
        case found: ContainerID => found.getName
        case other              => other.toString
      })
    val query = QueryAgentsOnLocation()
    query.setLocation(container(ContainerName.Main))
    val listed =
      values(query).exists({
        case found: AID => found.getLocalName == "made"
        case _          => false
      })
    s"main=$created,$reply,$at,$listed"
  }

  private def onMember: String = {
    val created = create("remote", classOf[JadeEchoAgent].getName, "x", own)
    s"member=$created,${ask("remote", 10000)}"
  }

  // 件数の指定が無ければ 1 件、-1 なら全部です
  private def search: String = {
    def count(change: SearchConstraints => Unit): Int = {
      val constraints = SearchConstraints()
      change(constraints)
      AMSService.search(this, AMSAgentDescription(), constraints).length
    }
    val all = count(_.setMaxResults(JLong.valueOf(-1)))
    s"search=${count(_ => ())},${all > 2}"
  }

  private def suspension: String = {
    val results =
      Seq("made", "remote").map(name => {
        state(name, AMSAgentDescription.SUSPENDED)
        val silent = ask(name, 2000) == "none"
        state(name, AMSAgentDescription.ACTIVE)
        // 止めていた間の依頼への返事を受け取ります
        val kept = receiveFrom(name, 10000)
        s"$silent,$kept"
      })
    s"suspended=${results.mkString(",")}"
  }

  private def removal: String = {
    val results =
      Seq("made", "remote").map(name => {
        val kill = KillAgent()
        kill.setAgent(AID(name, AID.ISLOCALNAME))
        val done = request(kill)
        s"$done,${ask(name, 2000) == "none"}"
      })
    s"killed=${results.mkString(",")}"
  }

  private def mtp: String = {
    val port = Using.resource(ServerSocket(0))(_.getLocalPort)
    val address = s"http://127.0.0.1:$port/acc"
    val install = InstallMTP()
    install.setContainer(container(own))
    install.setAddress(address)
    install.setClassName("jade.mtp.http.MessageTransportProtocol")
    val installed = request(install)
    val uninstall = UninstallMTP()
    uninstall.setContainer(container(own))
    uninstall.setAddress(address)
    s"mtp=$installed,${request(uninstall)}"
  }

  private def create(
      name: String,
      className: String,
      argument: String,
      on: String
  ): String = {
    val create = CreateAgent()
    create.setAgentName(name)
    create.setClassName(className)
    create.addArguments(argument)
    create.setContainer(container(on))
    request(create)
  }

  // 応答の結果の値です。1 つだけの値も、並びにして返します
  private def values(action: AgentAction): Seq[Any] =
    perform(action).fold(Nil)(reply => {
      getContentManager.extractContent(reply) match {
        case result: Result => result.getItems.toSeq[Any]
        case other          => Seq(other)
      }
    })

  private def ask(name: String, timeout: Long): String = {
    greet(name)
    receiveFrom(name, timeout)
  }

  private def receiveFrom(name: String, timeout: Long): String =
    answer(name, timeout).getOrElse("none")
}
