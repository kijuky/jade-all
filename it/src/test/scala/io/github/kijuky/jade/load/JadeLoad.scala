package io.github.kijuky.jade.load

import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.pekko.cluster.JadeTools
import jade.core.AID
import jade.core.Agent
import jade.core.Profile
import jade.core.Runtime
import jade.core.behaviours.CyclicBehaviour
import jade.lang.acl.ACLMessage
import jade.wrapper.AgentContainer

import java.util.concurrent.ConcurrentHashMap
import java.util.logging.Level
import java.util.logging.Logger

/** オリジナルの JADE のコンテナーです。 */
private[load] final class JadeLoad(
    container: AgentContainer,
    role: LoadPlatform.Role,
    address: String
) extends LoadPlatform {
  private val running = ConcurrentHashMap.newKeySet[String]()

  def id(localName: String): AgentId =
    AgentId(
      s"$localName@${role.platformName}",
      Seq(TransportAddress(address))
    )

  def spawn(localName: String, agent: LoadAgent): Unit = {
    container.acceptNewAgent(localName, JadeLoad.Adapted(agent)).start()
    running.add(localName)
    ()
  }

  def kill(localName: String): Unit = {
    container.getAgent(localName).kill()
    running.remove(localName)
    ()
  }

  def agents: Int =
    running.size

  def fibers: Int = 0

  def close(): Unit =
    container.kill()
}

private[load] object JadeLoad {

  def apply(role: LoadPlatform.Role, ports: LoadPlatform.Ports): JadeLoad = {
    Logger.getLogger("").setLevel(Level.OFF)
    val address = s"http://127.0.0.1:${ports.http}/acc"
    val main = role != LoadPlatform.Role.Member
    val settings = JadeTools.profile(main, ports.containers)
    if (main) {
      settings.setParameter(Profile.PLATFORM_ID, role.platformName)
      settings.setParameter("nomtp", "false")
      settings.setParameter(
        Profile.MTPS,
        s"jade.mtp.http.MessageTransportProtocol($address)"
      )
    }
    val runtime = Runtime.instance()
    runtime.setCloseVM(false)
    val container =
      if (main) runtime.createMainContainer(settings)
      else runtime.createAgentContainer(settings)
    new JadeLoad(container, role, address)
  }

  private final class Adapted(agent: LoadAgent) extends Agent {

    override protected def setup(): Unit = {
      agent.start().foreach(transmit)
      addBehaviour(Answering())
    }

    private def transmit(message: LoadAgent.Outgoing): Unit = {
      val made = ACLMessage(ACLMessage.INFORM)
      val to = AID(message.to.name, AID.ISGUID)
      message.to.addresses.foreach(to.addAddresses)
      made.addReceiver(to)
      made.setContent(message.content)
      send(made)
    }

    private class Answering extends CyclicBehaviour {
      override def action(): Unit =
        Option(receive()).fold(block())(message => {
          if (agent.pause.length > 0) Thread.sleep(agent.pause.toMillis)
          agent.receive(incoming(message)).foreach(transmit)
        })
    }
  }

  private def incoming(message: ACLMessage): LoadAgent.Incoming = {
    val sender = message.getSender
    LoadAgent.Incoming(
      AgentId(
        sender.getName,
        sender.getAddressesArray.toSeq.map(TransportAddress.apply)
      ),
      message.getPerformative == ACLMessage.FAILURE,
      Option(message.getContent).getOrElse("")
    )
  }
}
