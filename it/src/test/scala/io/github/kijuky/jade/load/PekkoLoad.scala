package io.github.kijuky.jade.load

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.typed.ActorRef
import org.apache.pekko.actor.typed.Behavior
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import scala.collection.concurrent.TrieMap
import scala.collection.immutable.Queue
import scala.concurrent.duration.Duration

/** `jade-on-pekko` のコンテナーです。 */
private[load] final class PekkoLoad(platform: PekkoPlatform)
    extends LoadPlatform {
  private val running = TrieMap.empty[String, ActorRef[AclMessage]]

  def id(localName: String): AgentId =
    platform.agentId(LocalName(localName))

  def spawn(localName: String, agent: LoadAgent): Unit = {
    val definition =
      PekkoAgent(context => {
        def send(messages: Seq[LoadAgent.Outgoing]): Unit =
          messages.foreach(message => context.send(ZioLoad.outgoing(message)))
        Behaviors.setup[AclMessage](actor => {
          running.put(localName, actor.self)
          send(agent.start())
          if (agent.pause == Duration.Zero) PekkoLoad.prompt(agent, send)
          else PekkoLoad.paced(agent, send, Queue.empty)
        })
      })
    ContainerTools.await(platform.spawn(LocalName(localName), definition))
    ()
  }

  def kill(localName: String): Unit = {
    running
      .remove(localName)
      .foreach(_ ! AclMessage(Performative.Inform, Nil, PekkoLoad.Stop))
  }

  def agents: Int =
    running.size

  def fibers: Int = 0

  def close(): Unit =
    platform.close()
}

private[load] object PekkoLoad {
  // エージェントを外から止める口が無いので、これを受け取ると自分で止まります
  private val Stop = "stop"
  private val Tick = "tick"

  def apply(role: LoadPlatform.Role, ports: LoadPlatform.Ports): PekkoLoad = {
    val containers = Endpoint.loopback(ports.containers)
    val name = PlatformName(role.platformName)
    val starting =
      role match {
        case LoadPlatform.Role.Main =>
          PekkoPlatform.main(name, containers, ports.http, 100)
        case LoadPlatform.Role.Far    => PekkoPlatform.start(name, ports.http)
        case LoadPlatform.Role.Member =>
          val local = Endpoint.loopback(Port.Any)
          PekkoPlatform.join(containers, local, ports.http)
      }
    new PekkoLoad(ContainerTools.await(starting))
  }

  private type Send = Seq[LoadAgent.Outgoing] => Unit

  private def prompt(agent: LoadAgent, send: Send): Behavior[AclMessage] =
    Behaviors.receiveMessage(message => {
      if (message.content == Stop) Behaviors.stopped
      else {
        send(agent.receive(ZioLoad.incoming(message)))
        Behaviors.same
      }
    })

  // 待つ間にスレッドを止めないように、届いたものは waiting にためて、時計の合図で 1 件ずつ応えます
  private def paced(
      agent: LoadAgent,
      send: Send,
      waiting: Queue[AclMessage]
  ): Behavior[AclMessage] =
    Behaviors.receive((context, message) => {
      def tick(): Unit = {
        val signal = AclMessage(Performative.Inform, Nil, Tick)
        context.scheduleOnce(agent.pause, context.self, signal)
        ()
      }
      message.content match {
        case Stop => Behaviors.stopped
        case Tick =>
          waiting.dequeueOption.fold(Behaviors.same)((first, rest) => {
            send(agent.receive(ZioLoad.incoming(first)))
            if (rest.nonEmpty) tick()
            paced(agent, send, rest)
          })
        case _ =>
          if (waiting.isEmpty) tick()
          paced(agent, send, waiting.enqueue(message))
      }
    })
}
