package io.github.kijuky.jade.common.df.federation

import io.github.kijuky.jade.common.df.AgentDescription
import io.github.kijuky.jade.common.df.DfCodec
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.Performative

/** iterated-fipa-request で少しずつ返している検索の、残りです。
  *
  * 依頼のたびに次の分を返し、尽きたら会話の終わりの印を付けます。JADE と同じです。
  */
private[jade] final case class Iterations(
    remaining: Map[(String, String), Seq[AgentDescription]]
) {

  /** 次の分を返します。`all` は、この会話の最初の依頼のときだけ使います。 */
  def next(
      message: AclMessage,
      request: DfCodec.Request,
      all: => Seq[AgentDescription],
      count: Int
  ): (Iterations, AclMessage) = {
    val key = Iterations.id(message)
    val left = remaining.getOrElse(key, all)
    val (now, later) = left.splitAt(count)
    val reply = message.reply(Performative.Inform, DfCodec.result(request, now))
    if (now.size < count) {
      val closed =
        reply.copy(userParameters = Map(Iterations.Terminated -> "true"))
      (Iterations(remaining.removed(key)), closed)
    } else (Iterations(remaining.updated(key, later)), reply)
  }

  def cancel(message: AclMessage): Iterations =
    Iterations(remaining.removed(Iterations.id(message)))
}

private[jade] object Iterations {
  val Protocol = "iterated-fipa-request"

  // JADE が、会話を終えたことを通知する項目です
  private val Terminated = "iterated-fipa-request-terminated-session"

  val Empty: Iterations = Iterations(Map.empty)

  private def id(message: AclMessage): (String, String) = {
    val sender = message.sender.fold("")(_.name)
    (AgentName.key(sender), message.conversationId)
  }
}
