package io.github.kijuky.jade.common.acl

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.ReplyId
import io.github.kijuky.jade.common.model.TransportAddress

import java.time.Instant

/** 読み書きのテストで使うメッセージです。 */
private[jade] object AclSamples {
  private val alice =
    AgentId("alice@a", Seq(TransportAddress("http://127.0.0.1:1/acc")))
  private val bob = AgentId("bob@b")

  val full: AclMessage =
    AclMessage(
      Performative.Request,
      Seq(bob),
      "say \"こんにちは\" (twice)\nplease"
    ).copy(
      sender = Some(alice),
      replyTo = Seq(alice),
      language = "fipa-sl",
      ontology = "an ontology",
      protocol = "fipa-request",
      conversationId = ConversationId("c-1"),
      replyWith = ReplyId("123"),
      inReplyTo = ReplyId("(a b)"),
      replyBy = Some(Instant.parse("2026-01-02T03:04:05.006Z")),
      userParameters = Map("trace" -> "x y")
    )

  val detailed: AgentId =
    AgentId(
      "erin@e",
      Seq(TransportAddress("http://127.0.0.1:2/acc")),
      Seq(
        AgentId("resolver@r", Seq(TransportAddress("http://127.0.0.1:3/acc")))
      ),
      Map("Owner" -> "a b")
    )
}
