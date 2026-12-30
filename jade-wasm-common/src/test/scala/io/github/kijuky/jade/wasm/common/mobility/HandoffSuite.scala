package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.Performative

/** 移動の会話の書き方です。 */
class HandoffSuite extends munit.FunSuite {
  test("転送するメッセージは、ASCII だけで運び、日本語も元に戻る") {
    val inner =
      AclMessage(
        Performative.Inform,
        Seq(AgentId("counter@jade")),
        "こんにちは \"JADE\"\n(改行)"
      ).copy(sender = Some(AgentId("相手@jade")))
    val written =
      Handoff.Forwarded(inner).to(AgentId("counter@pekko"), ConversationId("1"))
    assert(written.content.forall(_ < 128), written.content)
    assertEquals(Handoff.read(written), Some(Handoff.Forwarded(inner)))
  }
}
