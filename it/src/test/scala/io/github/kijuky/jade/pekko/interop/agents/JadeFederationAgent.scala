package io.github.kijuky.jade.pekko.interop.agents

import jade.core.AID
import jade.core.Agent
import jade.core.behaviours.OneShotBehaviour
import jade.domain.DFService
import jade.domain.FIPAAgentManagement.DFAgentDescription
import jade.domain.FIPAAgentManagement.FIPAManagementVocabulary
import jade.domain.FIPAAgentManagement.SearchConstraints
import jade.domain.FIPAAgentManagement.ServiceDescription
import jade.lang.acl.MessageTemplate

import java.lang.Long as JLong
import scala.annotation.tailrec
import scala.concurrent.Promise

/** JADE の DF を Pekko の DF の子にして、両方の DF から検索します。
  *
  * @param far Pekko の DF です。JADE の DF を子として登録しているかを確かめます
  * @param own この JADE の MTP のアドレスです
  */
class JadeFederationAgent(far: AID, own: String, got: Promise[String])
    extends Agent {

  override def setup(): Unit = {
    addBehaviour(new OneShotBehaviour(this) {
      override def action(): Unit = {
        DFService.register(JadeFederationAgent.this, mine)
        val df = AID(getDefaultDF.getName, AID.ISGUID)
        df.addAddresses(own)
        DFService.register(
          JadeFederationAgent.this,
          far,
          description(df, "fipa-df")
        )
        got.success(
          s"far=${search(far)} near=${search(getDefaultDF)} $iterated"
        )
      }
    })
  }

  private def mine: DFAgentDescription = {
    val self = AID(getAID.getName, AID.ISGUID)
    self.addAddresses(own)
    description(self, "echo")
  }

  private def description(agent: AID, kind: String): DFAgentDescription = {
    val service = ServiceDescription()
    service.setType(kind)
    service.setName(kind)
    val description = DFAgentDescription()
    description.setName(agent)
    description.addServices(service)
    description
  }

  private def wanted: DFAgentDescription = {
    val service = ServiceDescription()
    service.setType("echo")
    val description = DFAgentDescription()
    description.addServices(service)
    description
  }

  private def constraints(results: Long, depth: Long): SearchConstraints = {
    val constraints = SearchConstraints()
    constraints.setMaxResults(JLong.valueOf(results))
    constraints.setMaxDepth(JLong.valueOf(depth))
    constraints
  }

  private def search(df: AID): String =
    DFService
      .search(this, df, wanted, constraints(-1, 1))
      .map(_.getName.getLocalName)
      .sorted
      .mkString(",")

  // 1 件ずつ受け取り、会話を終えたという印が付くまで、同じ依頼を送ります
  private def iterated: String = {
    val request =
      DFService.createRequestMessage(
        this,
        far,
        FIPAManagementVocabulary.SEARCH,
        wanted,
        constraints(1, 0)
      )
    request.setProtocol("iterated-fipa-request")
    request.setConversationId("batches")
    @tailrec
    def next(sizes: Vector[Int]): Vector[Int] = {
      send(request)
      val template = MessageTemplate.MatchConversationId("batches")
      val reply =
        Option(blockingReceive(template, 10000))
          .getOrElse(sys.error(s"no reply after $sizes"))
      val found = sizes :+ DFService.decodeResult(reply.getContent).length
      val closed =
        Option(
          reply.getUserDefinedParameter(
            "iterated-fipa-request-terminated-session"
          )
        ).contains("true")
      if (closed || found.size > 5) found else next(found)
    }
    s"batches=${next(Vector.empty).mkString(",")}"
  }
}
