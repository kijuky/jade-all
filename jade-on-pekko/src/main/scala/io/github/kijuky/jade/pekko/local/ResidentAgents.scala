package io.github.kijuky.jade.pekko.local

import io.github.kijuky.jade.common.delivery.Outgoing
import io.github.kijuky.jade.common.local.IntraPlatform
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.local.PlatformKeys
import io.github.kijuky.jade.common.local.Registration
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Topic
import io.github.kijuky.jade.pekko.AgentContext
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.delivery.Router
import org.apache.pekko.actor.typed.ActorRef
import org.apache.pekko.actor.typed.ActorSystem
import org.apache.pekko.actor.typed.Scheduler
import org.apache.pekko.actor.typed.scaladsl.AskPattern.*
import org.apache.pekko.actor.typed.scaladsl.Behaviors
import org.apache.pekko.util.Timeout

import scala.collection.concurrent.TrieMap
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.duration.*

/** このコンテナーに居るエージェントの、起動・停止・中断と、トピックの購読を扱います。 */
private[pekko] final class ResidentAgents(
    system: ActorSystem[?],
    guardian: ActorRef[Guardian.Request],
    agents: TrieMap[String, ActorRef[AclMessage]],
    local: LocalDirectory,
    router: Router,
    intra: Option[IntraPlatform],
    keys: PlatformKeys,
    agentId: LocalName => AgentId
) {

  def spawn(localName: LocalName, agent: PekkoAgent): Future[AgentId] = {
    given ExecutionContext = system.executionContext
    given Timeout = 10.seconds
    given Scheduler = system.scheduler
    val outgoing =
      Outgoing(
        agentId(localName),
        ResidentAgents.sink(local, router),
        intra,
        () => local.keyring.get()
      )
    val context =
      AgentContext(
        agentId(localName),
        outgoing.send,
        (topic, registered) => subscribe(localName, topic, registered)
      )
    val behavior = Behaviors.setup[AclMessage](_ => agent.setup(context))
    def exists = s"$localName already exists"
    for {
      _ <- Future(require(localName.nonEmpty, "the agent name is empty"))
      _ <- Future(require(!agents.contains(AgentName.key(localName)), exists))
      _ <- intra.fold(Future.unit)(_.started(context.id))
      _ <-
        keys
          .registered(localName)
          .recoverWith({ case problem =>
            // メインに登録した名前は、返しておきます
            intra.foreach(_.stopped(context.id))
            Future.failed(problem)
          })
      isNew <- guardian.ask[Boolean](Guardian.Spawn(localName, behavior, _))
    } yield {
      require(isNew, exists)
      context.id
    }
  }

  def stateChanged(localName: LocalName, suspended: Boolean): Future[Unit] = {
    val found =
      if (suspended) local.suspend(localName) else local.resume(localName)
    intra
      .filter(_ => found)
      .fold(Future.unit)(_.stateChanged(localName, suspended))
  }

  def stopped(localName: LocalName): Unit = {
    local.publish(PlatformEvent.AgentDead(localName))
    local.forget(localName)
    local.topics.forget(localName).foreach(spread(_, false))
    intra.foreach(_.stopped(agentId(localName)))
  }

  private def subscribe(
      localName: LocalName,
      topic: AgentId,
      registered: Boolean
  ): Future[Unit] = {
    require(Topic.isTopic(topic), s"${topic.name} is not a topic")
    val registration = Registration(agentId(localName), topic.localName)
    local.topics.change(registration, registered)
    spread(registration, registered)
  }

  private def spread(
      registration: Registration,
      registered: Boolean
  ): Future[Unit] =
    intra.fold(Future.unit)(_.subscription(registration, registered))
}

private[pekko] object ResidentAgents {

  /** 確かめたメッセージを、このコンテナーの記録と配達に渡します。 */
  def sink(local: LocalDirectory, router: Router): Outgoing.Sink =
    new Outgoing.Sink {
      def sent(message: AclMessage): Unit = {
        local.sent(message)
      }

      def route(message: AclMessage): Unit = {
        router.route(message)
      }

      def route(message: AclMessage, receivers: Seq[AgentId]): Unit = {
        router.route(message, receivers)
      }

      def undeliverable(
          message: AclMessage,
          receiver: AgentId,
          reason: String
      ): Unit = {
        local.undeliverable(message, receiver, reason)
      }

      def warn(problem: String): Unit = {
        local.warn(problem)
      }
    }
}
