// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.acl

import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId

private[jade] object AclEncoder {
  def encode(message: AclMessage): String = {
    val head =
      Seq(
        message.sender.map(":sender" -> AgentIdentifier.write(_)),
        agents(":receiver", message.receivers),
        agents(":reply-to", message.replyTo),
        // JADE は content を語として書くと読み違えるので、常に引用符で囲みます
        Option.when(message.content.nonEmpty)(
          ":content" -> Expression.Verbatim(Expression.quoted(message.content))
        ),
        // 日時は数字で始まりますが、引用符で囲みません
        message.replyBy.map(at => {
          ":reply-by" -> Expression.Verbatim(FipaDate.write(at))
        })
      ).flatten
    val texts =
      Seq(
        ":reply-with" -> message.replyWith,
        ":in-reply-to" -> message.inReplyTo,
        ":encoding" -> message.encoding,
        ":language" -> message.language,
        ":ontology" -> message.ontology,
        ":protocol" -> message.protocol,
        ":conversation-id" -> message.conversationId
      )
    val user =
      message.userParameters.toSeq.map((key, value) => {
        s":X-${key.stripPrefix("X-")}" -> value
      })
    val tail =
      (texts ++ user).collect {
        case (name, value) if value.nonEmpty => name -> Expression.Atom(value)
      }
    val slots = Expression.slots(head ++ tail)
    Expression.list(message.performative.wireName, slots).render
  }

  private def agents(
      slot: String,
      ids: Seq[AgentId]
  ): Option[(String, Expression)] =
    Option.when(ids.nonEmpty)(
      slot -> Expression.list("set", ids.map(AgentIdentifier.write))
    )
}
