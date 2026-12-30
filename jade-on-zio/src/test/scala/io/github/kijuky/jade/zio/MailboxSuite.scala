package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.Performative
import zio.Duration

class MailboxSuite extends munit.FunSuite {

  private def message(performative: Performative, content: String) =
    AclMessage(performative, Nil, content)

  test("条件に合うメッセージだけを取り出し、ほかは順番のまま残す") {
    val got =
      ZioTesting.run(for {
        mailbox <- Mailbox.make
        _ <- mailbox.offer(message(Performative.Inform, "a"))
        _ <- mailbox.offer(message(Performative.Request, "b"))
        _ <- mailbox.offer(message(Performative.Inform, "c"))
        taken <-
          mailbox.take(MessageTemplate.performative(Performative.Request))
        first <- mailbox.take(MessageTemplate.any)
        second <- mailbox.take(MessageTemplate.any)
      } yield (taken.content, Seq(first.content, second.content)))
    assertEquals(got, ("b", Seq("a", "c")))
  }

  test("合うメッセージが届くまで待つ") {
    val conversation = ConversationId("x")
    val got =
      ZioTesting.run(for {
        mailbox <- Mailbox.make
        waiting <-
          mailbox.take(MessageTemplate.conversationId(conversation)).fork
        _ <- mailbox.offer(message(Performative.Inform, "other"))
        _ <-
          mailbox.offer(
            message(Performative.Inform, "mine").copy(conversationId =
              conversation
            )
          )
        got <- waiting.join
        left <- mailbox.size
      } yield (got.content, left))
    assertEquals(got, ("mine", 1))
  }

  test("時間内に届かなければ None で、届いていたメッセージは残る") {
    val got =
      ZioTesting.run(for {
        mailbox <- Mailbox.make
        _ <- mailbox.offer(message(Performative.Inform, "a"))
        timedOut <-
          mailbox.take(
            MessageTemplate.performative(Performative.Request),
            Duration.fromMillis(50)
          )
        polled <-
          mailbox.poll(!MessageTemplate.performative(Performative.Request))
      } yield (timedOut, polled.map(_.content)))
    assertEquals(got, (None, Some("a")))
  }
}
