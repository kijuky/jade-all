package io.github.kijuky.jade.common.df.federation

import io.github.kijuky.jade.common.df.AgentDescription
import io.github.kijuky.jade.common.df.Catalog
import io.github.kijuky.jade.common.df.DfCodec
import io.github.kijuky.jade.common.df.DfReplies
import io.github.kijuky.jade.common.df.DfState
import io.github.kijuky.jade.common.df.Outcome
import io.github.kijuky.jade.common.df.Service
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.ReplyId

import java.time.Clock
import java.time.Duration
import java.util.UUID

/** DF の検索です。指定の深さまで、子の DF にも尋ねます。 */
private[jade] object FederatedSearch {

  /** 子の DF の返事を待つ上限です。依頼の reply-by がこれより早ければ、そちらを使います。 */
  private val Patience = Duration.ofMinutes(5)

  /** 返事を待つのをやめる時刻を、自分に通知する印です。 */
  val TimedOut: ReplyId = ReplyId("df-search-timeout")

  // 子の DF の返事です。失敗や、届かなかった通知は、何も見つからなかった扱いです
  def collect(state: DfState, message: AclMessage): Outcome = {
    val conversation = message.conversationId
    val (federation, reply) =
      message.performative match {
        case Performative.Inform =>
          val found = DfCodec.readResult(message.content).getOrElse(Nil)
          state.federation.answered(conversation, found)
        case _ if message.inReplyTo == TimedOut =>
          state.federation.giveUp(conversation)
        case Performative.Agree => (state.federation, None)
        case _                  => state.federation.answered(conversation, Nil)
      }
    Outcome(state.copy(federation = federation), reply.toSeq, None)
  }

  def search(
      state: DfState,
      self: AgentId,
      message: AclMessage,
      request: DfCodec.Request,
      limit: Int
  )(using clock: Clock): Outcome = {
    val wanted = count(request.maxResults, limit)
    def local = state.catalog.search(request.description)
    if (message.protocol == Iterations.Protocol) {
      val (iterations, reply) =
        state.iterations.next(message, request, local, wanted)
      Outcome(state.copy(iterations = iterations), Seq(reply), None)
    } else if (request.searchId.exists(state.federation.hasServed)) {
      val refused = DfReplies.failure(message, request, "internal-error")
      Outcome(state, Seq(refused), None)
    } else {
      val federation =
        request.searchId.fold(state.federation)(state.federation.serve)
      val found = local.take(wanted)
      val depth = request.maxDepth.getOrElse(0)
      val children =
        if (found.size < wanted && depth > 0) {
          federated(state.catalog, self)
        } else Nil
      if (children.isEmpty) {
        val result = DfCodec.result(request, found)
        val reply = message.reply(Performative.Inform, result)
        Outcome(state.copy(federation = federation), Seq(reply), None)
      } else {
        val pending =
          Federation.Pending(
            message,
            request,
            found,
            wanted,
            children.size
          )
        delegate(state, federation, pending, children, depth - 1)
      }
    }
  }

  // 子の DF は、fipa-df のサービスを登録した、ほかの DF です
  private def federated(catalog: Catalog, own: AgentId): Seq[AgentId] =
    catalog
      .search(AgentDescription(None, Seq(Service("fipa-df"))))
      .flatMap(_.agent)
      .filterNot(child => child.name.equalsIgnoreCase(own.name))

  private def delegate(
      state: DfState,
      federation: Federation,
      pending: Federation.Pending,
      children: Seq[AgentId],
      depth: Int
  )(using clock: Clock): Outcome = {
    val request = pending.request
    val conversation = s"df-search-${UUID.randomUUID()}"
    val searchId = request.searchId.getOrElse(conversation)
    val asks =
      children.map(child => {
        val content =
          DfCodec.delegation(
            child,
            request.description,
            pending.wanted - pending.found.size,
            depth,
            ConversationId(searchId)
          )
        AclMessage(Performative.Request, Seq(child), content).copy(
          language = DfCodec.language,
          ontology = DfCodec.ontology,
          protocol = "fipa-request",
          conversationId = ConversationId(conversation),
          replyWith = ReplyId(conversation)
        )
      })
    val wait =
      pending.message.replyBy
        .map(Duration.between(clock.instant(), _))
        .map(wait => if (wait.isNegative) Duration.ZERO else wait)
        .filter(_.compareTo(Patience) < 0)
        .getOrElse(Patience)
    val next =
      federation.serve(ConversationId(searchId)).await(
        ConversationId(conversation),
        pending
      )
    Outcome(
      state.copy(federation = next),
      asks,
      Some(conversation -> wait)
    )
  }

  // JADE と同じです。指定が無ければ 1 件（FIPA のデフォルト）、負の値か上限を超える指定は上限までです
  private def count(asked: Option[Int], limit: Int): Int = {
    val wanted = asked.getOrElse(1)
    if (wanted < 0 || wanted > limit) limit else wanted
  }
}
