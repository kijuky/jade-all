package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.common.acl.AgentIdentifier
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.pekko.AgentContext
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.concurrent.Promise
import scala.concurrent.duration.FiniteDuration

/** WASM のエージェントに頼み、答えを確かめる相手です。 */
private[jade] final class Judge(platform: PekkoPlatform) {
  private val received = LinkedBlockingQueue[AclMessage]()
  private val context = Promise[AgentContext]()

  ContainerTools.await(
    platform.spawn(
      LocalName("judge"),
      PekkoAgent(own => {
        context.success(own)
        Behaviors.receiveMessage[AclMessage](message => {
          received.put(message)
          Behaviors.same
        })
      })
    )
  )

  def send(to: AgentId, content: String): Unit = {
    ContainerTools
      .await(context.future)
      .send(AclMessage(Performative.Request, Seq(to), content))
  }

  /** 次に届いた答えの、送信者と内容です。 */
  def next(): (AgentId, String) = {
    val message =
      Option(received.poll(20, TimeUnit.SECONDS))
        .getOrElse(sys.error("no answer"))
    (message.sender.getOrElse(AgentId("")), message.content)
  }

  def ask(to: AgentId, content: String): String = {
    send(to, content)
    next() match {
      case (_, answer) => answer
    }
  }

  /** `duration` の間に届いた答えの内容です。 */
  def during(duration: FiniteDuration): Seq[String] = {
    Thread.sleep(duration.toMillis)
    Iterator
      .continually(Option(received.poll()))
      .takeWhile(_.nonEmpty)
      .flatten
      .map(_.content)
      .toSeq
  }

  /** `agent` に、`dock` の居るプラットフォームへ移るように頼みます。 */
  def go(agent: AgentId, dock: AgentId): Unit = {
    send(agent, s"go ${AgentIdentifier.write(dock).render}")
  }

  /** `agent` を `dock` の居るプラットフォームに移し、移った後の ID と、そのときの答えを返します。 */
  def move(agent: AgentId, dock: AgentId): (AgentId, String) = {
    go(agent, dock)
    next()
  }
}
