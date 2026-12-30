package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.security.crypto.Algorithms
import io.github.kijuky.jade.common.security.crypto.Protection
import zio.Queue

/** 1 つのコンテナーで、JADE-S と同じ形の署名と暗号化をして送ります。 */
class KeysSuite extends munit.FunSuite {
  private def secret(platform: ZioPlatform) =
    AclMessage(
      Performative.Inform,
      Seq(platform.agentId(LocalName("receiver"))),
      "ひみつ"
    ).copy(language = "plain", conversationId = ConversationId("c-1"))

  private def sent(protection: Protection, keys: Boolean) =
    ZioTesting.run(
      for {
        platform <- ZioPlatform.local(PlatformName("one"))
        _ <- platform.useKeys(Algorithms.standard).when(keys)
        got <- Queue.unbounded[AclMessage]
        replies <- Queue.unbounded[AclMessage]
        _ <- platform.spawn(LocalName("receiver"), ZioTesting.recorder(got))
        sender = ZioTesting.sender(Seq(secret(platform)), protection, replies)
        _ <- platform.spawn(LocalName("sender"), sender)
        message <- got.take.race(replies.take)
      } yield (
        message.performative,
        message.content,
        Protection.signer(message),
        Protection.encrypted(message)
      )
    )

  test("署名して暗号化し、受け取る側で確かめて元に戻す") {
    assertEquals(
      sent(Protection(true, true), true),
      (Performative.Inform, "ひみつ", Some("sender@one"), true)
    )
  }

  test("署名だけなら、暗号化しない") {
    assertEquals(
      sent(Protection(true, false), true),
      (Performative.Inform, "ひみつ", Some("sender@one"), false)
    )
  }

  test("鍵を使っていなければ送らず、AMS が失敗を返す") {
    assertEquals(sent(Protection(true, true), false).head, Performative.Failure)
  }
}
