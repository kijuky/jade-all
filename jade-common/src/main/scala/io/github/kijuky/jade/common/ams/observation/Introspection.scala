package io.github.kijuky.jade.common.ams.observation

import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.local.Observation
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName

import java.util.concurrent.atomic.AtomicReference
import scala.collection.immutable.VectorMap

/** JADE の監視ツール（オントロジー JADE-Introspection）の購読を受けて、イベントを通知します。
  *
  * 1 つずつ順に処理するので、購読を始めたときの姿と、その後のイベントは、起きた順に届きます。
  */
private[jade] final class Introspection(
    platform: PlatformName,
    host: Host,
    send: AclMessage => Unit
) {
  private val state =
    AtomicReference(
      Introspection.State(
        PlatformView(
          platform,
          host,
          Seq(ContainerName.Main),
          VectorMap.empty,
          Nil
        ),
        Map.empty,
        Observations(platform, Map.empty)
      )
    )

  def publish(event: PlatformEvent): Unit = {
    change(current => {
      val (next, news) = current.view.apply(event)
      // 止まったツールには、もう通知しません
      val left =
        event match {
          case PlatformEvent.AgentDead(localName) =>
            current.tools.removed(AgentName.key(localName))
          case _ => current.tools
        }
      left.values.foreach(tell(_, news))
      val (reacted, told) = current.observations.react(event)
      told.foreach(notify)
      Introspection.State(next, left, reacted)
    })
  }

  /** @param envelope 通知に使う、中身の無いメッセージです
    * @param description プラットフォームの説明（ap-description）です
    */
  def subscribe(
      tool: AgentId,
      envelope: AclMessage,
      description: Expression
  ): Unit = {
    change(current => {
      tell(envelope, current.view.snapshot(description))
      val key = AgentName.key(tool.localName)
      current.copy(tools = current.tools.updated(key, envelope))
    })
  }

  def cancel(tool: AgentId): Unit = {
    change(current => {
      current.copy(tools = current.tools.removed(AgentName.key(tool.localName)))
    })
  }

  /** このコンテナーのエージェントの観測を、始めるか終えます。 */
  def observe(
      kind: Observation,
      tool: AgentId,
      target: AgentId,
      on: Boolean
  ): Unit = {
    change(current => {
      if (on) {
        val (next, started) =
          current.observations.start(kind, tool, target, notifier)
        notify(started)
        current.copy(observations = next)
      } else
        current.copy(observations =
          current.observations.stop(kind, tool, target)
        )
    })
  }

  // 通知する順を、変えた順にそろえます
  private def change(step: Introspection.State => Introspection.State): Unit =
    synchronized {
      state.set(step(state.get()))
    }

  private def notifier: AgentId =
    AgentId(s"${AgentName.Ams}@$platform")

  private def notify(news: Observations.News): Unit = {
    val message =
      AclMessage(
        Performative.Inform,
        Seq(news.tool),
        Expression.Group(Seq(news.content)).render
      )
    send(
      message.copy(
        sender = Some(notifier),
        language = "fipa-sl0",
        ontology = Introspection.Ontology,
        conversationId =
          ConversationId(s"${news.tool.name}${news.conversation}")
      )
    )
  }

  private def tell(envelope: AclMessage, news: Seq[Expression]): Unit = {
    news.foreach(record => {
      // SL の述語の引数は、名前を付けずに並べます
      val occurred = Expression.list("occurred", Seq(record))
      send(envelope.copy(content = Expression.Group(Seq(occurred)).render))
    })
  }
}

private[jade] object Introspection {
  val Ontology = "JADE-Introspection"

  private final case class State(
      view: PlatformView,
      tools: Map[String, AclMessage],
      observations: Observations
  )
}
