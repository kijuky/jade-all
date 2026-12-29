package io.github.kijuky.jade.scaladsl

import jade.lang.acl.ACLMessage

class MessageSuite extends munit.FunSuite {
  private val alice = Aid.global("alice@test")

  test("指定した項目だけを設定する") {
    val message =
      Message(Performative.Request, Seq(alice), "hello").withProtocol(
        Protocol.Request
      )

    assertEquals(message.performative, Some(Performative.Request))
    assertEquals(message.protocol, Some(Protocol.Request))
    assertEquals(message.content, Some("hello"))
    assertEquals(message.receivers, Seq(alice))
    assertEquals(message.ontology, None)
    assertEquals(message.conversationId, None)
    assertEquals(message.sender, None)
    assertEquals(message.replyBy, None)
    assertEquals(message.userParameters, Map.empty[String, String])
  }

  test("返信は会話の ID を引き継ぎ、宛先が送信者になる") {
    val message =
      Message(Performative.Request).withConversationId("c1").withOntology(
        "o"
      ).withLanguage("l")
    message.setSender(alice)

    val reply = message.reply(Performative.Agree, "ok")

    assertEquals(reply.receivers, Seq(alice))
    assertEquals(reply.conversationId, Some("c1"))
    assertEquals(reply.ontology, Some("o"))
    assertEquals(reply.language, Some("l"))
    assertEquals(reply.content, Some("ok"))
  }

  test("パフォーマティブと内容でパターンマッチする") {
    val received =
      Seq(
        Message(Performative.Request).withContent("a"),
        Message(Performative.Inform)
      )

    val matched =
      received.collect {
        case Performative.Request(content) => s"request:$content"
        case Performative.Inform(content)  => s"inform:$content"
      }

    assertEquals(matched, Seq("request:a", "inform:"))
  }

  test("ユーザー定義の項目を読む") {
    val message = Message(Performative.Inform)
    message.addUserDefinedParameter("key", "value")

    assertEquals(message.userParameters, Map("key" -> "value"))
  }

  test("すべてのパフォーマティブは番号から引ける") {
    Performative.values.foreach(p => {
      assertEquals(Performative.of(p.code), Some(p))
    })
    assertEquals(Performative.of(ACLMessage.UNKNOWN), None)
  }

  test("すべてのプロトコルは名前から引ける") {
    Protocol.values.foreach(p => assertEquals(Protocol.of(p.fipaName), Some(p)))
    assertEquals(Protocol.of("unknown"), None)
  }

  // match は Scala の予約語ですが、JADE のメソッド名なのでバッククォートで呼びます
  test("条件を組み合わせる") {
    val message =
      Message(Performative.Inform).withProtocol(
        Protocol.Query
      ).withConversationId("c1")
    message.setSender(alice)
    val inform = Template.performative(Performative.Inform)
    val request = Template.performative(Performative.Request)

    assert((inform && Template.protocol(Protocol.Query)).`match`(message))
    assert((request || Template.conversationId("c1")).`match`(message))
    assert((!request && Template.sender(alice)).`match`(message))
    assert(!Template.matching(_.content.isDefined).`match`(message))
    assert(!Template.ontology("o").`match`(message))
    assert(Template.all.`match`(message))
  }

  test("JADE のコレクションと Seq を行き来する") {
    assertEquals(Seq("a", "b").toLeapList.toSeq[String], Seq("a", "b"))
  }
}
