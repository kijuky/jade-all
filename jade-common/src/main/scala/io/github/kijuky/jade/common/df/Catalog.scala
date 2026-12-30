package io.github.kijuky.jade.common.df

import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.Performative

import java.time.Clock

/** DF が持つ、登録された説明と購読です。変更のたびに、条件に合う購読者への通知を返します。 */
private[jade] final case class Catalog(
    entries: Map[String, AgentDescription],
    subscriptions: Map[(String, String), Catalog.Subscription]
)(using clock: Clock) {
  def register(key: String, description: AgentDescription): Catalog.Answer =
    Either.cond(
      // 期限の切れた登録は、無いものとして扱います
      entries.get(key).forall(_.isExpired(clock.instant())),
      changed(key, Some(description)),
      "already-registered"
    )

  def modify(key: String, description: AgentDescription): Catalog.Answer =
    Either.cond(
      entries.contains(key),
      changed(key, Some(description)),
      "not-registered"
    )

  def deregister(key: String): Catalog.Answer =
    Either.cond(entries.contains(key), changed(key, None), "not-registered")

  def search(wanted: AgentDescription): Seq[AgentDescription] = {
    val now = clock.instant()
    entries.values
      .filter(found => !found.isExpired(now) && found.matches(wanted))
      .toSeq
  }

  /** 購読を足します。今の登録に条件に合うものがあれば、最初の通知も返します。 */
  def subscribe(
      message: AclMessage,
      iota: Expression,
      wanted: AgentDescription
  ): (Catalog, Seq[AclMessage]) = {
    val subscription = Catalog.Subscription(message, iota, wanted)
    val found = search(wanted)
    val first = Option.when(found.nonEmpty)(subscription.notice(found))
    val added = subscriptions.updated(Catalog.id(message), subscription)
    (copy(subscriptions = added), first.toSeq)
  }

  def unsubscribe(message: AclMessage): Catalog =
    copy(subscriptions = subscriptions.removed(Catalog.id(message)))

  /** 通知を送れなかった会話の購読を外します。 */
  def drop(conversationId: ConversationId): Catalog =
    copy(subscriptions =
      subscriptions.filterNot({ case ((_, conversation), _) =>
        conversation == conversationId
      })
    )

  // 外れたものは、サービスの無い説明で通知します
  private def changed(
      key: String,
      description: Option[AgentDescription]
  ): (Catalog, Seq[AclMessage]) = {
    val old = entries.get(key)
    val next = description.fold(entries.removed(key))(entries.updated(key, _))
    val notices =
      subscriptions.values.toSeq.flatMap(subscription => {
        val gone =
          old
            .filter(_.matches(subscription.wanted))
            .map(found => AgentDescription(found.agent))
        description
          .filter(_.matches(subscription.wanted))
          .orElse(gone)
          .map(found => subscription.notice(Seq(found)))
      })
    (copy(entries = next), notices)
  }
}

private[jade] object Catalog {
  private type Answer = Either[String, (Catalog, Seq[AclMessage])]

  def apply()(using Clock): Catalog =
    Catalog(Map.empty, Map.empty)

  final case class Subscription(
      message: AclMessage,
      iota: Expression,
      wanted: AgentDescription
  ) {
    def notice(found: Seq[AgentDescription]): AclMessage =
      message.reply(Performative.Inform, DfCodec.notification(iota, found))
  }

  private def id(message: AclMessage): (String, String) = {
    val sender = message.sender.fold("")(_.name)
    (AgentName.key(sender), message.conversationId)
  }
}
