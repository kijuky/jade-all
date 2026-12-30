package io.github.kijuky.jade.pekko.interop.agents

import io.github.kijuky.jade.pekko.interop.JadeDescriptionCheck
import io.github.kijuky.jade.pekko.interop.JadeEchoAgent
import jade.core.AID
import jade.core.Agent
import jade.domain.AMSService
import jade.domain.DFService
import jade.domain.FIPAAgentManagement.AMSAgentDescription
import jade.domain.FIPAAgentManagement.DFAgentDescription
import jade.domain.FIPAAgentManagement.SearchConstraints
import jade.domain.FIPAAgentManagement.ServiceDescription
import jade.domain.FIPAException
import jade.lang.acl.ACLMessage
import jade.lang.acl.MessageTemplate

import scala.util.Failure
import scala.util.Success
import scala.util.Try

/** JADE の DFService と AMSService でメインコンテナーを操作し、結果を judge に通知します。 */
class JadeConformanceAgent extends Agent {

  override protected def setup(): Unit = {
    val result =
      Try(
        Seq(
          yellowPages,
          subscription,
          whitePages,
          clash,
          twin,
          JadeDescriptionCheck(this),
          bytes
        ).mkString(" ")
      )
    val report = ACLMessage(ACLMessage.INFORM)
    report.addReceiver(AID("judge", AID.ISLOCALNAME))
    report.setContent(result.fold(_.toString, identity))
    send(report)
  }

  // 名前を入れない説明は、購読の条件に使います
  private def template(kind: String): DFAgentDescription = {
    val service = ServiceDescription()
    service.setType(kind)
    service.setName("s")
    val description = DFAgentDescription()
    description.addServices(service)
    description
  }

  private def description(kind: String): DFAgentDescription = {
    val description = template(kind)
    description.setName(getAID)
    description
  }

  private def failure(body: => Any): String =
    Try(body) match {
      case Failure(e: FIPAException) =>
        Seq("already-registered", "not-registered")
          .find(e.getMessage.contains)
          .getOrElse(e.getMessage)
      case Failure(e) => e.toString
      case Success(_) => "accepted"
    }

  private def types(found: Array[DFAgentDescription]): String =
    found
      .flatMap(one => {
        val services = one.getAllServices
        Iterator
          .continually(services)
          .takeWhile(_.hasNext)
          .map(_.next() match {
            case service: ServiceDescription => service.getType
            case other                       => other.toString
          })
      })
      .mkString(",")

  private def yellowPages: String = {
    DFService.register(this, description("a"))
    val again = failure(DFService.register(this, description("a")))
    DFService.modify(this, description("b"))
    val modified =
      types(DFService.search(this, getDefaultDF, DFAgentDescription()))
    DFService.deregister(this)
    val missing = failure(DFService.deregister(this))
    s"again=$again modified=$modified missing=$missing"
  }

  private def fromDf(): ACLMessage = {
    val sender = MessageTemplate.MatchSender(getDefaultDF)
    Option(blockingReceive(sender, 10000)).getOrElse(sys.error("no notice"))
  }

  private def subscription: String = {
    val unlimited = SearchConstraints()
    unlimited.setMaxResults(-1L)
    val subscribe =
      DFService.createSubscriptionMessage(
        this,
        getDefaultDF,
        template("watched"),
        unlimited
      )
    send(subscribe)
    DFService.register(this, description("watched"))
    val added = types(DFService.decodeNotification(fromDf().getContent))
    DFService.deregister(this)
    val notice = fromDf()
    val removed = DFService.decodeNotification(notice.getContent).length
    val cancel = notice.createReply()
    cancel.setPerformative(ACLMessage.CANCEL)
    cancel.setContent(s"((action $getDefaultDF (cancel)))")
    send(cancel)
    val cancelled = ACLMessage.getPerformative(fromDf().getPerformative)
    s"added=$added removed=$removed cancelled=$cancelled"
  }

  private def whitePages: String = {
    val mine = AMSAgentDescription()
    mine.setName(getAID)
    val found = AMSService.search(this, mine).length
    val twice = failure(AMSService.register(this, mine))
    val ghost = AMSAgentDescription()
    ghost.setName(AID("ghost", AID.ISLOCALNAME))
    ghost.setState(AMSAgentDescription.ACTIVE)
    val absent = failure(AMSService.deregister(this, ghost))
    s"found=$found twice=$twice absent=$absent"
  }

  // 別のコンテナーにある名前では起動できないことを確かめます。続けて、元のエージェントに送れることも確かめます
  private def clash: String = {
    val refused =
      Try(
        getContainerController.createNewAgent(
          "Mirror",
          classOf[JadeEchoAgent].getName,
          Array.empty[AnyRef]
        )
      )
    val named =
      refused.failed.toOption.exists(_.toString.contains("Name-clash"))
    s"clash=$named"
  }

  // 自分のコンテナーにある名前でもう一度起動しようとしても、元のエージェントが残ることを確かめます
  private def twin: String = {
    def create() =
      getContainerController.createNewAgent(
        "twin",
        classOf[JadeEchoAgent].getName,
        Array.empty[AnyRef]
      )
    create().start()
    val refused = Try(create()).isFailure
    val request = ACLMessage(ACLMessage.REQUEST)
    val peer = AID("twin", AID.ISLOCALNAME)
    request.addReceiver(peer)
    request.setContent("hi")
    send(request)
    val reply = blockingReceive(MessageTemplate.MatchSender(peer), 10000)
    val alive = Option(reply).exists(_.getContent == "jade:hi")
    // 失敗したときに原因が分かるように、返ってきた内容も残します
    val detail = if (alive) "" else s" (reply=$reply)"
    s"twin=$refused,$alive$detail"
  }

  // どの値のバイトも含む内容を送り、同じものが返るかを確かめます
  private def bytes: String = {
    val sent = Array.tabulate[Byte](256)(_.toByte)
    val request = ACLMessage(ACLMessage.REQUEST)
    val peer = AID("mirror", AID.ISLOCALNAME)
    request.addReceiver(peer)
    request.setByteSequenceContent(sent)
    send(request)
    val reply = blockingReceive(MessageTemplate.MatchSender(peer), 10000)
    val same = reply.getByteSequenceContent.sameElements(sent)
    s"bytes=$same"
  }
}
