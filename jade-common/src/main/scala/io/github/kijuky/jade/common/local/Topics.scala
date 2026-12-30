package io.github.kijuky.jade.common.local

import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.LocalName

import java.util.concurrent.atomic.AtomicReference

/** エージェントがトピックを登録したことを表します。
  *
  * @param topic トピックの名前です
  */
private[jade] final case class Registration(agent: AgentId, topic: String)

/** このコンテナーが持つ、トピックの登録の表です。JADE と同じく、すべてのコンテナーが同じ内容を持ちます。 */
private[jade] final class Topics {
  // 鍵は、エージェントの名前の鍵と、トピックの名前です
  private val table = AtomicReference(Map.empty[(String, String), Registration])

  def change(registration: Registration, registered: Boolean): Unit = {
    val key = keyOf(registration)
    table.updateAndGet(current => {
      if (registered) current.updated(key, registration)
      else current.removed(key)
    })
    ()
  }

  /** エージェントの登録を全部外して、外したものを返します。 */
  def forget(localName: LocalName): Seq[Registration] = {
    val agent = AgentName.key(localName)
    def mine(registration: Registration): Boolean =
      AgentName.key(registration.agent.localName) == agent
    val before =
      table.getAndUpdate(_.filterNot({ case (_, found) => mine(found) }))
    before.values.filter(mine).toSeq
  }

  def all: Seq[Registration] =
    table.get().values.toSeq

  /** このトピックに送られたメッセージを受け取るエージェントです。 */
  def interested(topic: String): Seq[AgentId] = {
    val sent = levels(topic)
    all
      .filter(registration => {
        val registered = levels(registration.topic)
        val prefix = registered.takeWhile(_ != "*")
        if (prefix.size < registered.size) sent.startsWith(prefix)
        else registered == sent
      })
      .map(_.agent)
      .distinctBy(agent => AgentName.key(agent.localName))
  }

  private def keyOf(registration: Registration): (String, String) =
    (AgentName.key(registration.agent.localName), registration.topic)

  private def levels(topic: String): Seq[String] =
    topic.split('.').toSeq.filter(_.nonEmpty)
}
