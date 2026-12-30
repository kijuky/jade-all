package io.github.kijuky.jade.common.security.crypto

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId

/** 届いたメッセージを、エージェントに渡す形に戻します。 */
private[jade] object Unsealing {

  /** 保護されていなければ、送信者が付けた印を除きます。保護されていれば、`keyring` で確かめて元に戻します。 */
  def open(
      keyring: Option[Keyring],
      message: AclMessage,
      receiver: AgentId
  ): Either[String, AclMessage] =
    if (!Sealed.isSealed(message)) Right(Keyring.unmarked(message))
    else
      keyring
        .toRight("this container has no keys")
        .flatMap(_.opening.open(message, receiver))
}
