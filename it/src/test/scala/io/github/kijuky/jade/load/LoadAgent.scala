package io.github.kijuky.jade.load

import io.github.kijuky.jade.common.model.AgentId

import scala.concurrent.duration.FiniteDuration

/** どのプラットフォームでも同じに動く、負荷テストのエージェントです。1 つのエージェントの中では、同時に呼ばれません。 */
private[load] trait LoadAgent {

  /** 起動したときに送るメッセージです。 */
  def start(): Seq[LoadAgent.Outgoing]

  /** 届いたメッセージに応えて送るメッセージです。 */
  def receive(message: LoadAgent.Incoming): Seq[LoadAgent.Outgoing]

  /** 1 件を受け取ってから応えるまで、わざと待つ時間です。 */
  def pause: FiniteDuration
}

private[load] object LoadAgent {

  final case class Outgoing(to: AgentId, content: String)

  /** @param failed 届けられなかったという、AMS の FAILURE です */
  final case class Incoming(from: AgentId, failed: Boolean, content: String)
}
