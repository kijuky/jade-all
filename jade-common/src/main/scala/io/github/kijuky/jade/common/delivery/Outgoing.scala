package io.github.kijuky.jade.common.delivery

import io.github.kijuky.jade.common.local.IntraPlatform
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.security.crypto.Keyring
import io.github.kijuky.jade.common.security.crypto.Protection

import java.security.PublicKey
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.Promise

/** 1 つのエージェントが送るメッセージの権限を確かめ、求められた保護を付けて配ります。
  *
  * 確認を待つ間も、送った順を保ちます。
  */
private[jade] final class Outgoing(
    sender: AgentId,
    local: Outgoing.Sink,
    intra: Option[IntraPlatform],
    keyring: () => Option[Keyring]
) {
  private given ExecutionContext = ExecutionContext.parasitic

  private val last = AtomicReference(Future.unit)

  def send(message: AclMessage, protection: Protection): Unit = {
    val secured = intra.exists(_.secured)
    if (!secured && keyring().isEmpty && protection.isEmpty) {
      local.sent(message)
      local.route(message)
    } else {
      val done = Promise[Unit]()
      last
        .getAndSet(done.future)
        .flatMap(_ => checked(message, protection))
        .onComplete(result => {
          result.failed.foreach(error => local.warn(s"cannot send: $error"))
          done.success(())
        })
    }
  }

  private def checked(
      message: AclMessage,
      protection: Protection
  ): Future[Unit] =
    Future
      .traverse(message.receivers)(receiver => {
        intra
          .filter(_.secured)
          .fold(Future.successful(true))(_.maySend(sender, receiver))
          .recover(_ => false)
          .map(receiver -> _)
      })
      .flatMap(answers => {
        val (allowed, denied) = answers.partition((_, may) => may)
        denied.foreach((receiver, _) => {
          local.undeliverable(message, receiver, "NOT AUTHORIZED")
        })
        deliver(message, protection, allowed.map((receiver, _) => receiver))
      })

  private def deliver(
      message: AclMessage,
      protection: Protection,
      receivers: Seq[AgentId]
  ): Future[Unit] =
    if (protection.isEmpty) {
      local.sent(message)
      local.route(message, receivers)
      Future.unit
    } else {
      receivers.foldLeft(Future.unit)((previous, receiver) => {
        previous.flatMap(_ => sealedFor(message, protection, receiver))
      })
    }

  // 暗号化は相手の鍵を使うので、宛先ごとに作ります
  private def sealedFor(
      message: AclMessage,
      protection: Protection,
      receiver: AgentId
  ): Future[Unit] =
    keyring().fold({
      local.undeliverable(message, receiver, "the platform has no keys")
      Future.unit
    })(ring => {
      val key =
        if (protection.encrypt) keyOf(ring, receiver)
        else Future.successful(None)
      key.map(found => {
        ring
          .sealing
          .seal(message, protection, found.map(receiver -> _))
          .fold(
            local.undeliverable(message, receiver, _),
            made => {
              local.sent(made)
              local.route(made, Seq(receiver))
            }
          )
      })
    })

  private def keyOf(
      ring: Keyring,
      receiver: AgentId
  ): Future[Option[PublicKey]] =
    ring
      .trustedKey(receiver)
      .orElse(ring.publicKeyOf(receiver.localName))
      .fold(
        intra.fold[Future[Option[PublicKey]]](Future.successful(None))(
          _.publicKey(receiver.localName)
            .map(_.map(ring.cryptography.publicKey))
        )
      )(found => Future.successful(Some(found)))
}

private[jade] object Outgoing {

  /** 確かめたメッセージを渡す先です。 */
  trait Sink {

    /** 送ったことを記録します。 */
    def sent(message: AclMessage): Unit

    /** メッセージに書いた宛先のすべてに配ります。 */
    def route(message: AclMessage): Unit

    def route(message: AclMessage, receivers: Seq[AgentId]): Unit

    /** 配れなかったことを、送信者に通知します。 */
    def undeliverable(
        message: AclMessage,
        receiver: AgentId,
        reason: String
    ): Unit

    def warn(problem: String): Unit
  }
}
