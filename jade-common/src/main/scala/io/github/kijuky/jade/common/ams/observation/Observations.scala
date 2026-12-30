package io.github.kijuky.jade.common.ams.observation

import io.github.kijuky.jade.common.acl.AclCodec
import io.github.kijuky.jade.common.acl.AgentIdentifier
import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.local.Observation
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName

/** Sniffer と Introspector が、このコンテナーのどのエージェントを見ているかと、ツールへの通知です。
  *
  * @param watchers 見られているエージェントの名前の鍵と、観測の種類から、ツールを引きます
  */
private[jade] final case class Observations(
    platform: PlatformName,
    watchers: Map[(String, Observation), Map[String, AgentId]]
) {

  /** 観測を始めて、その通知を返します。 */
  def start(
      kind: Observation,
      tool: AgentId,
      target: AgentId,
      notifier: AgentId
  ): (Observations, Observations.News) = {
    val key = (AgentName.key(target.localName), kind)
    val tools =
      watchers
        .getOrElse(key, Map.empty)
        .updated(AgentName.key(tool.localName), tool)
    val started =
      Expression.list(
        "start-notify",
        Expression.slots(Seq(":observed" -> identifier(target.localName)))
      )
    val action =
      Expression.list(
        "action",
        Seq(AgentIdentifier.write(notifier), started)
      )
    val content = Expression.list("done", Seq(action))
    (
      copy(watchers = watchers.updated(key, tools)),
      Observations.News(tool, ConversationId("-control"), content)
    )
  }

  def stop(
      kind: Observation,
      tool: AgentId,
      target: AgentId
  ): Observations = {
    val key = (AgentName.key(target.localName), kind)
    val left =
      watchers
        .getOrElse(key, Map.empty)
        .removed(AgentName.key(tool.localName))
    copy(watchers = watchers.updated(key, left))
  }

  /** イベントを見ているツールへの通知と、反映した後の状態を返します。 */
  def react(event: PlatformEvent): (Observations, Seq[Observations.News]) =
    event match {
      case PlatformEvent.MessageSent(message) =>
        val news =
          message.sender.toSeq.flatMap(sender => {
            val tools = watching(sender.localName, Observation.values*)
            message.receivers.flatMap(receiver => {
              tell(tools, exchanged("sent-message", message, receiver))
            })
          })
        (this, news)
      case PlatformEvent.MessagePosted(message, receiver) =>
        val tools = watching(receiver.localName, Observation.values*)
        (this, tell(tools, exchanged("posted-message", message, receiver)))
      case PlatformEvent.MessageReceived(message, receiver) =>
        val tools = watching(receiver.localName, Observation.Debug)
        val news = exchanged("received-message", message, receiver)
        (this, tell(tools, news))
      case PlatformEvent.AgentSuspended(localName) =>
        (this, changed(localName, "Active", "Suspended"))
      case PlatformEvent.AgentResumed(localName) =>
        (this, changed(localName, "Suspended", "Active"))
      case PlatformEvent.AgentDead(localName) =>
        (forget(AgentName.key(localName)), Nil)
      case _ => (this, Nil)
    }

  // 止まったエージェントは、見られる側からも、見る側からも外します
  private def forget(gone: String): Observations =
    copy(watchers =
      watchers
        .filterNot({ case ((observed, _), _) => observed == gone })
        .view
        .mapValues(_.removed(gone))
        .toMap
    )

  private def watching(
      localName: LocalName,
      kinds: Observation*
  ): Seq[AgentId] = {
    val key = AgentName.key(localName)
    kinds
      .flatMap(kind => watchers.get((key, kind)).toSeq.flatMap(_.values))
      .distinct
  }

  private def tell(
      tools: Seq[AgentId],
      event: => Expression
  ): Seq[Observations.News] =
    if (tools.isEmpty) Nil
    else {
      val content = Observations.occurred(event)
      tools.map(Observations.News(_, ConversationId("-event"), content))
    }

  private def changed(
      localName: LocalName,
      from: String,
      to: String
  ): Seq[Observations.News] = {
    def state(name: String) =
      Expression.list(
        "agent-state",
        Expression.slots(Seq(":name" -> Expression.Atom(name)))
      )
    val event =
      Expression.list(
        "changed-agent-state",
        Expression.slots(
          Seq(
            ":agent" -> identifier(localName),
            ":from" -> state(from),
            ":to" -> state(to)
          )
        )
      )
    tell(watching(localName, Observation.Debug), event)
  }

  private def exchanged(
      event: String,
      message: AclMessage,
      receiver: AgentId
  ): Expression = {
    val carried =
      Expression.list(
        "acl-message",
        Expression.slots(
          Seq(
            ":acl-representation" -> Expression.Atom(AclCodec.representation),
            ":payload" -> Expression.Atom(AclCodec.encode(message))
          )
        )
      )
    val sender = message.sender.getOrElse(receiver)
    // 宛先にプラットフォームの名前が無いこともあるので、補います
    val to = identifier(receiver.localName)
    Expression.list(
      event,
      Expression.slots(
        Seq(
          ":sender" -> AgentIdentifier.write(sender),
          ":receiver" -> to,
          ":message" -> carried
        )
      )
    )
  }

  private def identifier(localName: LocalName): Expression =
    AgentIdentifier.write(AgentId(s"$localName@$platform"))
}

private[jade] object Observations {

  /** ツールに送る中身です。`conversation` は、会話の ID の、ツールの名前に続く部分です。 */
  final case class News(
      tool: AgentId,
      conversation: ConversationId,
      content: Expression
  )

  /** イベントの通知の形にします。SL の述語の引数は、名前を付けずに並べます。 */
  private def occurred(event: Expression): Expression = {
    val record =
      Expression.list(
        "event-record",
        Expression.slots(Seq(":what" -> event))
      )
    Expression.list("occurred", Seq(record))
  }
}
