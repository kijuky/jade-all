package io.github.kijuky.jade.pekko.interop

import jade.core.Agent
import jade.domain.DFService
import jade.domain.FIPAAgentManagement.DFAgentDescription
import jade.domain.FIPAAgentManagement.Property
import jade.domain.FIPAAgentManagement.ServiceDescription

import java.time.Clock
import java.util.Date

/** DF の説明の全部の項目で絞り込めて、返った説明が登録したものと同じかを確かめます。 */
object JadeDescriptionCheck {

  // 説明の全部の項目で絞り込めて、返った説明が登録したものと同じかを確かめます
  def apply(agent: Agent): String = {
    val hour = 3600 * 1000L
    def service = {
      val result = ServiceDescription()
      result.setType("full")
      result.setName("everything")
      result.setOwnership("me")
      result.addProtocols("fipa-request")
      result.addLanguages("fipa-sl")
      result.addOntologies("weather")
      result.addProperties(Property("size", java.lang.Long.valueOf(5)))
      result.addProperties(Property("code", "007"))
      result
    }
    def description(until: Long) = {
      val result = DFAgentDescription()
      result.setName(agent.getAID)
      result.addOntologies("top")
      result.addServices(service)
      result.setLeaseTime(Date(Clock.systemUTC().millis() + until))
      result
    }
    def count(change: ServiceDescription => Unit): Int = {
      val wanted = ServiceDescription()
      wanted.setType("full")
      change(wanted)
      val template = DFAgentDescription()
      template.addServices(wanted)
      DFService.search(agent, template).length
    }
    DFService.register(agent, description(hour))
    val template = DFAgentDescription()
    template.addServices(service)
    template.addOntologies("TOP")
    val found = DFService.search(agent, template)
    val back =
      found.headOption
        .map(_.getAllServices.next().asInstanceOf[ServiceDescription])
        .map(back => {
          val values = back.getAllProperties
          val first = values.next().asInstanceOf[Property].getValue
          val second = values.next().asInstanceOf[Property].getValue
          s"${first.getClass.getSimpleName}:$first," +
            s"${second.getClass.getSimpleName}:$second"
        })
    val misses =
      Seq[ServiceDescription => Unit](
        _.setOwnership("you"),
        _.addProtocols("fipa-query"),
        _.addLanguages("kif"),
        _.addOntologies("news"),
        _.addProperties(Property("size", java.lang.Long.valueOf(6)))
      ).map(count).sum
    DFService.modify(agent, description(-hour))
    val expired = count(_ => ())
    DFService.deregister(agent)
    s"described=${found.length},$misses,$expired,${back.getOrElse("none")}"
  }
}
