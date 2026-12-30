package io.github.kijuky.jade.common.df

import io.github.kijuky.jade.common.acl.ManagementContent
import io.github.kijuky.jade.common.df.federation.FederatedSearch
import io.github.kijuky.jade.common.df.federation.Iterations
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.ReplyId

import java.time.Clock

/** DF（イエローページ）が、1 通の依頼にどう答えるかです。答えを送ることと、返事を待つ時間を計ることは、実行環境ごとに書きます。 */
private[jade] object DfAnswers {

  /** 返事を待つのをやめる時刻を、DF が自分に通知する印です。 */
  val TimedOut: ReplyId = FederatedSearch.TimedOut

  /** @param self DF 自身の ID です。子の DF に尋ねるときの送信者になります */
  def answer(
      state: DfState,
      self: AgentId,
      message: AclMessage,
      limit: Int
  )(using clock: Clock): Outcome =
    if (state.federation.pending.contains(message.conversationId)) {
      FederatedSearch.collect(state, message)
    } else if (
      message.protocol == Iterations.Protocol &&
      message.performative == Performative.Cancel
    ) {
      val left = state.iterations.cancel(message)
      Outcome(state.copy(iterations = left), Nil, None)
    } else {
      message.performative match {
        case Performative.Subscribe =>
          updated(state, subscribe(state.catalog, message))
        case Performative.Cancel =>
          val done =
            message.reply(
              Performative.Inform,
              ManagementContent.done(message.content.trim.drop(1).dropRight(1))
            )
          val left = state.catalog.unsubscribe(message)
          Outcome(state.copy(catalog = left), Seq(done), None)
        // 通知が届かなければ AMS が failure を返すので、その購読はやめます
        case Performative.Failure =>
          val left = state.catalog.drop(message.conversationId)
          Outcome(state.copy(catalog = left), Nil, None)
        case _ => request(state, self, message, limit)
      }
    }

  private def updated(
      state: DfState,
      result: (Catalog, Seq[AclMessage])
  ): Outcome = {
    val (catalog, replies) = result
    Outcome(state.copy(catalog = catalog), replies, None)
  }

  private def request(
      state: DfState,
      self: AgentId,
      message: AclMessage,
      limit: Int
  )(using clock: Clock): Outcome =
    DfCodec
      .readRequest(message.content)
      .fold(
        problem => {
          Outcome(state, Seq(DfReplies.notUnderstood(message, problem)), None)
        },
        request => {
          if (request.operation == Operation.Search) {
            FederatedSearch
              .search(state, self, message, request, limit)
          } else {
            val result = change(state.catalog, message, request)
            updated(state, result)
          }
        }
      )

  private def change(
      catalog: Catalog,
      message: AclMessage,
      request: DfCodec.Request
  ): (Catalog, Seq[AclMessage]) = {
    val description = request.description
    val key =
      AgentName.key(description.agent.orElse(message.sender).fold("")(_.name))
    val answer =
      request.operation match {
        case Operation.Register => catalog.register(key, description)
        case Operation.Modify   => catalog.modify(key, description)
        case _                  => catalog.deregister(key)
      }
    answer.fold(
      reason => (catalog, Seq(DfReplies.failure(message, request, reason))),
      (next, notices) => {
        val done = message.reply(Performative.Inform, DfCodec.done(request))
        (next, done +: notices)
      }
    )
  }

  private def subscribe(
      catalog: Catalog,
      message: AclMessage
  ): (Catalog, Seq[AclMessage]) =
    DfCodec
      .readSubscription(message.content)
      .fold(
        problem => (catalog, Seq(DfReplies.notUnderstood(message, problem))),
        (iota, wanted) => catalog.subscribe(message, iota, wanted)
      )
}
