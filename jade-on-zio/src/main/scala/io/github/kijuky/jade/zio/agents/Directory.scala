package io.github.kijuky.jade.zio.agents

import io.github.kijuky.jade.common.df.Catalog
import io.github.kijuky.jade.common.df.DfAnswers
import io.github.kijuky.jade.common.df.DfState
import io.github.kijuky.jade.common.df.federation.Federation
import io.github.kijuky.jade.common.df.federation.Iterations
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.zio.AgentContext
import io.github.kijuky.jade.zio.ZioAgent
import zio.Clock
import zio.Duration
import zio.Scope
import zio.ZIO

import java.time.Clock as JavaClock

/** `df` という名前で動かす、DF（イエローページ）のエージェントです。答え方は jade-on-pekko と共有します。 */
private[zio] object Directory {
  val localName: LocalName = LocalName("df")

  /** @param limit 1 回の検索で返す件数の上限です */
  def agent(limit: Int): ZioAgent =
    ZioAgent(context => {
      Clock.javaClock.flatMap(clock => {
        val empty =
          DfState(Catalog()(using clock), Federation.Empty, Iterations.Empty)
        ZIO.iterate(empty)(_ => true)(state => {
          context.receive.flatMap(step(context, limit, clock, state, _))
        })
      })
    })

  // 依頼 1 件の例外で DF が止まらないように、状態を残して続けます
  private def step(
      context: AgentContext,
      limit: Int,
      clock: JavaClock,
      state: DfState,
      message: AclMessage
  ): ZIO[Scope, Nothing, DfState] =
    ZIO
      .attempt(DfAnswers.answer(state, context.id, message, limit)(using clock))
      .foldZIO(
        error => ZIO.logWarning(s"df failed: $error").as(state),
        outcome => {
          val replies = ZIO.foreachDiscard(outcome.replies)(context.send)
          val timers =
            ZIO.foreachDiscard(outcome.waiting)((conversation, wait) => {
              val timeout =
                AclMessage(Performative.Failure).copy(
                  conversationId = ConversationId(conversation),
                  inReplyTo = DfAnswers.TimedOut
                )
              context.remind(timeout).delay(Duration.fromJava(wait)).forkScoped
            })
          (replies *> timers).as(outcome.state)
        }
      )
}
