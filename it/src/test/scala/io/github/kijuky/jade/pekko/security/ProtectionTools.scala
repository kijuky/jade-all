package io.github.kijuky.jade.pekko.security

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.security.crypto.Protection
import io.github.kijuky.jade.pekko.PekkoAgent
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit

/** 署名と暗号化のテストで使う手続きです。 */
abstract class ProtectionTools extends munit.FunSuite {
  protected val both: Protection = Protection(true, true)

  protected def recorder(got: LinkedBlockingQueue[AclMessage]): PekkoAgent =
    PekkoAgent(_ => {
      Behaviors.receiveMessage[AclMessage](message => {
        got.put(message)
        Behaviors.same
      })
    })

  protected def sender(
      message: AclMessage,
      protection: Protection,
      got: LinkedBlockingQueue[AclMessage]
  ): PekkoAgent =
    PekkoAgent(context => {
      context.send(message, protection)
      Behaviors.receiveMessage[AclMessage](reply => {
        got.put(reply)
        Behaviors.same
      })
    })

  protected def next(got: LinkedBlockingQueue[AclMessage]): AclMessage =
    Option(got.poll(30, TimeUnit.SECONDS)).getOrElse(fail("no message"))

  protected def secret(to: AgentId): AclMessage =
    AclMessage(Performative.Inform, Seq(to), "ひみつ")
      .copy(language = "plain", conversationId = ConversationId("c-1"))

  protected def verifyReceived(
      message: AclMessage,
      signer: String,
      encrypted: Boolean
  ): Unit = {
    assertEquals(message.content, "ひみつ")
    assertEquals(message.language, "plain")
    assertEquals(message.conversationId, "c-1")
    assertEquals(Protection.signer(message), Some(signer))
    assertEquals(Protection.encrypted(message), encrypted)
  }
}
