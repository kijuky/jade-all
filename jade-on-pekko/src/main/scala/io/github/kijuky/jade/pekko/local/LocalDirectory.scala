package io.github.kijuky.jade.pekko.local

import io.github.kijuky.jade.common.ams.observation.Introspection
import io.github.kijuky.jade.common.local.AgentControl
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.local.Topics
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.security.crypto.Keyring
import io.github.kijuky.jade.common.security.crypto.Unsealing
import org.apache.pekko.actor.typed.ActorRef
import org.apache.pekko.actor.typed.ActorSystem

import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicReference
import scala.collection.concurrent.TrieMap
import scala.concurrent.Future

/** このコンテナーに居るエージェントに配ります。 */
private[pekko] final class LocalDirectory(
    agents: TrieMap[String, ActorRef[AclMessage]],
    system: ActorSystem[?],
    bounce: (AclMessage, AgentId, String) => Unit,
    override val control: Future[AgentControl],
    forward: (AclMessage, AgentId) => Unit,
    override val httpAddress: Future[String],
    events: PlatformEvent => Unit
) extends LocalAgents {

  /** 署名と暗号化を使うときの鍵です。 */
  val keyring: AtomicReference[Option[Keyring]] = AtomicReference(None)

  override val topics: Topics = Topics()

  override def residents: Seq[LocalName] =
    agents.values.map(ActorNames.agentName).toSeq

  override def publish(event: PlatformEvent): Unit = {
    events(event)
  }

  override def routeOut(message: AclMessage, receiver: AgentId): Unit = {
    forward(message, receiver)
  }

  // 止めているエージェントの、届いたメッセージです。None は止めていないことを表します
  private val held =
    ConcurrentHashMap[String, Option[Vector[(AclMessage, AgentId)]]]()

  private def contains(localName: LocalName): Boolean =
    agents.contains(AgentName.key(localName))

  def suspend(localName: LocalName): Boolean = {
    val found = contains(localName)
    if (found) {
      held.merge(AgentName.key(localName), Some(Vector.empty), (old, _) => old)
      publish(PlatformEvent.AgentSuspended(localName))
    }
    found
  }

  /** 取っておいたメッセージを、届いた順に配ります。 */
  def resume(localName: LocalName): Boolean = {
    val key = AgentName.key(localName)
    held.computeIfPresent(
      key,
      (_, messages) => {
        messages.foreach(
          _.foreach({ case (message, receiver) =>
            agents.get(key).foreach(hand(_, message, receiver))
          })
        )
        publish(PlatformEvent.AgentResumed(localName))
        None
      }
    )
    contains(localName)
  }

  def forget(localName: LocalName): Unit = {
    held.remove(AgentName.key(localName))
    ()
  }

  // 監視ツールの通信は観測しません。観測の通知を観測すると、終わらなくなります
  private def observed(event: => PlatformEvent, message: AclMessage): Unit = {
    if (message.ontology != Introspection.Ontology) publish(event)
  }

  def sent(message: AclMessage): Unit = {
    observed(PlatformEvent.MessageSent(message), message)
  }

  private def hand(
      agent: ActorRef[AclMessage],
      message: AclMessage,
      receiver: AgentId
  ): Unit = {
    agent ! message
    observed(PlatformEvent.MessageReceived(message, receiver), message)
  }

  // 保護されたメッセージは、確かめて元に戻してから渡します
  override def deliver(message: AclMessage, receiver: AgentId): Boolean =
    if (!contains(receiver.localName)) false
    else {
      Unsealing
        .open(keyring.get(), message, receiver)
        .fold(
          problem => {
            // 失敗の理由で暗号文を探れないように、送信者には同じ文面を返します
            warn(s"cannot open a message to ${receiver.name}: $problem")
            undeliverable(message, receiver, "cannot open the message")
            true
          },
          pass(_, receiver)
        )
    }

  private def pass(message: AclMessage, receiver: AgentId): Boolean = {
    val key = AgentName.key(receiver.localName)
    val agent = agents.get(key)
    agent.foreach(found => {
      observed(PlatformEvent.MessagePosted(message, receiver), message)
      val kept =
        held.computeIfPresent(
          key,
          (_, messages) => messages.map(_ :+ (message -> receiver))
        )
      if (Option(kept).flatten.isEmpty) {
        hand(found, message, receiver)
      }
    })
    agent.isDefined
  }

  override def warn(problem: String): Unit = {
    system.log.warn(problem)
  }

  override def undeliverable(
      message: AclMessage,
      receiver: AgentId,
      reason: String
  ): Unit = {
    warn(s"cannot deliver a message to ${receiver.name}: $reason")
    bounce(message, receiver, reason)
  }
}
