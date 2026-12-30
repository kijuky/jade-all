// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.acl

import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.ReplyId

import java.nio.charset.Charset

private[jade] object AclDecoder {
  def decode(source: String, charset: Charset): Either[String, AclMessage] =
    Expression.parse(source, charset).flatMap {
      case Expression.Group(Expression.Atom(name) +: slots) =>
        Performative
          .of(name)
          .toRight(s"unknown performative: $name")
          .map(message(_, Expression.pairs(slots).toMap))
      case _ => Left("not an ACL message")
    }

  private def message(
      performative: Performative,
      slots: Map[String, Expression]
  ): AclMessage = {
    val lower = slots.map(_.toLowerCase -> _)
    def text(name: String): String =
      lower.get(name).fold("")(_.text)
    AclMessage(
      performative,
      lower.get(":receiver").fold(Nil)(agents),
      text(":content")
    ).copy(
      sender = lower.get(":sender").flatMap(AgentIdentifier.read),
      replyTo = lower.get(":reply-to").fold(Nil)(agents),
      language = text(":language"),
      encoding = text(":encoding"),
      ontology = text(":ontology"),
      protocol = text(":protocol"),
      conversationId = ConversationId(text(":conversation-id")),
      replyWith = ReplyId(text(":reply-with")),
      inReplyTo = ReplyId(text(":in-reply-to")),
      replyBy = FipaDate.read(text(":reply-by")),
      userParameters =
        slots.collect {
          case (name, value) if name.toLowerCase.startsWith(":x-") =>
            name.drop(3) -> value.text
        }
    )
  }

  private def agents(set: Expression): Seq[AgentId] =
    set match {
      case Expression.Group(_ +: items) => items.flatMap(AgentIdentifier.read)
      case _                            => Nil
    }
}
