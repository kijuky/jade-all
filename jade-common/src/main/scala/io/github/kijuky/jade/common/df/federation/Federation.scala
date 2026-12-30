package io.github.kijuky.jade.common.df.federation

import io.github.kijuky.jade.common.df.AgentDescription
import io.github.kijuky.jade.common.df.DfCodec
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.Performative

/** 連合している DF にまたがる検索の、途中の状態です。
  *
  * @param pending 子の DF に尋ねた会話の ID から、返事を待っている検索を引きます
  * @param served これまでに引き受けた search-id です。同じ検索が循環して戻るのを拒否します
  */
private[jade] final case class Federation(
    pending: Map[String, Federation.Pending],
    served: Seq[String]
) {
  def hasServed(searchId: ConversationId): Boolean =
    served.contains(searchId)

  // JADE は 16 件ですが、同時の検索が多くても循環を見逃さないように、多めに覚えます
  def serve(searchId: ConversationId): Federation =
    copy(served = (served :+ searchId).takeRight(256))

  def await(
      conversation: ConversationId,
      search: Federation.Pending
  ): Federation =
    copy(pending = pending.updated(conversation, search))

  /** 子の返事を足します。件数がそろうか、すべての子が答えたら、応答を返します。 */
  def answered(
      conversation: ConversationId,
      found: Seq[AgentDescription]
  ): (Federation, Option[AclMessage]) =
    pending
      .get(conversation)
      .fold[(Federation, Option[AclMessage])]((this, None))(search => {
        val next = search.add(found)
        if (next.isDone) finish(conversation, next)
        else (await(conversation, next), None)
      })

  /** 返事を待つのをやめて、集まった分で応答を返します。 */
  def giveUp(conversation: ConversationId): (Federation, Option[AclMessage]) =
    pending
      .get(conversation)
      .fold[(Federation, Option[AclMessage])]((this, None))(
        finish(conversation, _)
      )

  private def finish(
      conversation: ConversationId,
      search: Federation.Pending
  ): (Federation, Option[AclMessage]) =
    (copy(pending = pending.removed(conversation)), Some(search.reply))
}

private[jade] object Federation {
  val Empty: Federation = Federation(Map.empty, Nil)

  /** 返事を待っている検索です。
    *
    * @param waiting まだ答えていない子の数です
    */
  final case class Pending(
      message: AclMessage,
      request: DfCodec.Request,
      found: Seq[AgentDescription],
      wanted: Int,
      waiting: Int
  ) {
    def add(more: Seq[AgentDescription]): Federation.Pending = {
      val all = (found ++ more).distinctBy(_.agent.map(key))
      copy(found = all, waiting = waiting - 1)
    }

    def isDone: Boolean =
      waiting <= 0 || found.size >= wanted

    def reply: AclMessage =
      message.reply(
        Performative.Inform,
        DfCodec.result(request, found.take(wanted))
      )

    private def key(agent: AgentId): String =
      AgentName.key(agent.name)
  }
}
