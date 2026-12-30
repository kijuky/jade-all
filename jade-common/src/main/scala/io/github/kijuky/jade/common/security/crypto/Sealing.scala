package io.github.kijuky.jade.common.security.crypto

import io.github.kijuky.jade.common.acl.AclCodec
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.security.Attempts
import io.github.kijuky.jade.common.security.serialization.SecurityData
import io.github.kijuky.jade.common.security.serialization.SecurityObjects

import java.nio.charset.StandardCharsets
import java.security.PublicKey

/** 本文を署名か暗号化して、送れる形にします。 */
private[jade] final class Sealing(keyring: Keyring) {

  /** 本文の全体を、署名か暗号化したメッセージにします。
    *
    * JADE-S と同じく、本文に署名してから暗号化します。
    *
    * @param receiver 暗号化する相手と、その公開鍵です
    */
  def seal(
      message: AclMessage,
      protection: Protection,
      receiver: Option[(AgentId, PublicKey)]
  ): Either[String, AclMessage] =
    for {
      from <- message.sender.toRight("no sender")
      keys <-
        keyring
          .own(from.localName)
          .toRight(s"no keys for ${from.name}")
      plain = AclCodec.encode(message).getBytes(StandardCharsets.UTF_8)
      signature <-
        Attempts.attempt(
          Option.when(protection.sign)(
            SecurityData(
              keyring.algorithms.signature,
              0,
              keyring.cryptography.sign(keys.keys.getPrivate, plain),
              from.name,
              keys.keys.getPublic.getEncoded
            )
          )
        )
      encrypted <-
        if (!protection.encrypt) Right((None, plain))
        else encryptedFor(receiver, plain)
    } yield {
      val (encryption, payload) = encrypted
      val objects =
        SecurityObjects(signature, encryption, message.conversationId)
      val wrapped =
        Sealed(
          payload,
          SecurityObjects.encode(objects),
          keys.certificate,
          AclCodec.representation,
          StandardCharsets.UTF_8
        )
      wrapped.message(message.sender, message.receivers)
    }

  private def encryptedFor(
      receiver: Option[(AgentId, PublicKey)],
      plain: Array[Byte]
  ): Either[String, (Option[SecurityData], Array[Byte])] =
    receiver
      .toRight("no public key of the receiver")
      .flatMap((to, key) => {
        Attempts.attempt(keyring.cryptography.encrypt(key, plain)).map(
          (wrapped, body) => {
            val data =
              SecurityData(
                keyring.algorithms.symmetric,
                keyring.algorithms.symmetricKeySize,
                wrapped,
                to.name,
                key.getEncoded
              )
            (Some(data), body)
          }
        )
      })
}
