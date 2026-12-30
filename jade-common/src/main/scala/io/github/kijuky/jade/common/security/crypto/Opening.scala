package io.github.kijuky.jade.common.security.crypto

import io.github.kijuky.jade.common.acl.AclCodec
import io.github.kijuky.jade.common.jicp.codec.LeapAcl
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.security.Attempts
import io.github.kijuky.jade.common.security.serialization.SecurityData
import io.github.kijuky.jade.common.security.serialization.SecurityObjects

import java.nio.charset.Charset
import java.util.Base64

/** 届いた保護を確かめて、元のメッセージに戻します。 */
private[jade] final class Opening(keyring: Keyring) {
  private val Signatures = "SHA(1|256|384|512)withRSA".r

  private def local(agent: AgentId): Boolean =
    agent.platformName.forall(_.equalsIgnoreCase(keyring.platform))

  /** 保護を確かめて、元のメッセージに戻します。 */
  def open(
      message: AclMessage,
      receiver: AgentId
  ): Either[String, AclMessage] =
    for {
      from <- message.sender.toRight("no sender")
      found <- Sealed.of(message).toRight("malformed")
      objects <- Attempts.attempt(SecurityObjects.decode(found.security))
      plain <-
        objects.encryption.fold(Right(found.payload))(
          decrypted(receiver, _, found.payload)
        )
      trusted <-
        objects.signature.fold(Right(false))(
          verified(from, plain, _, found.certificate)
        )
      inner <- decoded(plain, found.representation, found.charset, from)
    } yield {
      val signed =
        objects.signature.toSeq.flatMap(data => {
          val key = Base64.getEncoder.encodeToString(data.publicKey)
          (Protection.SignerKey -> key) +:
            Option.when(trusted)(Protection.SignedBy -> from.name).toSeq
        })
      val marks =
        signed ++ objects.encryption.map(_ => Protection.Encrypted -> "true")
      inner.copy(userParameters =
        Keyring.unmarked(inner).userParameters ++ marks
      )
    }

  private def decrypted(
      receiver: AgentId,
      data: SecurityData,
      body: Array[Byte]
  ): Either[String, Array[Byte]] =
    keyring
      .own(receiver.localName)
      .toRight(s"no keys for ${receiver.name}")
      .filterOrElse(
        // 方式の名前は送信者が指定するので、useKeys で決めたものだけを受け付けます
        _ => data.algorithm == keyring.algorithms.symmetric,
        s"unsupported cipher ${data.algorithm}"
      )
      .flatMap(keys => {
        Attempts.attempt(
          keyring.cryptography
            .decrypt(data.algorithm, keys.keys.getPrivate, data.data, body)
        )
      })

  // 外側の送信者と、署名した中の送信者が同じことを確かめます
  private def decoded(
      plain: Array[Byte],
      representation: String,
      charset: Charset,
      from: AgentId
  ): Either[String, AclMessage] =
    (
      if (representation == AclCodec.representation)
        AclCodec.decode(String(plain, charset), charset)
      else LeapAcl.decode(plain)
    )
      .filterOrElse(
        _.sender.exists(_.name.equalsIgnoreCase(from.name)),
        "the sender does not match"
      )

  // 署名が正しくなければ Left です。正しければ、鍵の所有者を確かめられたかを返します
  private def verified(
      from: AgentId,
      plain: Array[Byte],
      signature: SecurityData,
      certificate: Array[Byte]
  ): Either[String, Boolean] =
    Attempts.attempt(keyring.cryptography.publicKey(signature.publicKey))
      .flatMap(key => {
        val trusted =
          keyring.trustedKey(from).contains(key) || local(from) && certified(
            from,
            signature.publicKey,
            certificate
          )
        // 鍵を登録した送信者は、その鍵でなければ拒否します。ほかは、所有者を確かめられていないまま届けます
        val required = keyring.trustedKey(from).isDefined && !local(from)
        val valid =
          Signatures.matches(signature.algorithm) &&
            from.name.equalsIgnoreCase(signature.principal) && Attempts.attempt(
              keyring.cryptography
                .verify(signature.algorithm, key, plain, signature.data)
            ).contains(true)
        Either.cond(
          valid && (trusted || !required),
          trusted,
          s"cannot verify the signature of ${from.name}"
        )
      })

  private def certified(
      from: AgentId,
      encoded: Array[Byte],
      certificate: Array[Byte]
  ): Boolean =
    Attempts.attempt(
      keyring.cryptography.verify(
        keyring.algorithms.signature,
        keyring.authority,
        Cryptography.certified(from.localName, encoded),
        certificate
      )
    ).contains(true)
}
