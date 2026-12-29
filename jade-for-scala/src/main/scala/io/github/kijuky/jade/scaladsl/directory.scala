package io.github.kijuky.jade.scaladsl

import jade.core.AID
import jade.domain.DFService
import jade.domain.FIPAAgentManagement.DFAgentDescription
import jade.domain.FIPAAgentManagement.ServiceDescription

/** サービスを DF（イエローページ）に登録します。登録した分は、エージェントの終了時に取り消します。 */
def register(services: Service*)(using agent: JadeAgent): Unit = {
  val isFirst = agent.registered.isEmpty
  agent.registered ++= services
  val description = DFAgentDescription()
  description.setName(agent.getAID)
  agent.registered.foreach(service => {
    val entry = serviceDescription(service.serviceType)
    entry.setName(service.name)
    description.addServices(entry)
  })
  if (isFirst) DFService.register(agent, description)
  else DFService.modify(agent, description)
}

/** 指定した種類のサービスを持つエージェントを DF で探します。 */
def search(serviceType: String)(using agent: JadeAgent): Seq[AID] = {
  val query = DFAgentDescription()
  query.addServices(serviceDescription(serviceType))
  DFService.search(agent, query).toSeq.map(_.getName)
}

private def serviceDescription(serviceType: String): ServiceDescription = {
  val description = ServiceDescription()
  description.setType(serviceType)
  description
}
