package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.delivery.Outgoing
import io.github.kijuky.jade.common.local.IntraPlatform
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.security.crypto.Keyring
import io.github.kijuky.jade.common.security.crypto.Protection
import io.github.kijuky.jade.zio.delivery.Router
import io.github.kijuky.jade.zio.jicp.ZioEngine
import zio.UIO
import zio.ZIO

import java.util.concurrent.atomic.AtomicReference

/** エージェントが送るメッセージを、権限を確かめ、求められた保護を付けて配ります。
  *
  * JADE-S のプラットフォームに参加しているときと、鍵を使うときは、jade-on-pekko と同じ [[Outgoing]] を通します。
  */
private[zio] final class Sending(
    router: Router,
    intra: Option[IntraPlatform],
    keyring: AtomicReference[Option[Keyring]],
    engine: ZioEngine,
    observer: Observer
) {

  /** `sender` が送るための関数です。 */
  def from(sender: AgentId): (AclMessage, Protection) => UIO[Unit] = {
    val outgoing = Outgoing(sender, sink, intra, () => keyring.get())
    (message, protection) => {
      val checked =
        intra.exists(_.secured) || keyring.get().nonEmpty || !protection.isEmpty
      if (checked) ZIO.succeed(outgoing.send(message, protection))
      else sent(message) *> router.route(message)
    }
  }

  private def sent(message: AclMessage): UIO[Unit] =
    observer.observed(PlatformEvent.MessageSent(message), message)

  // Outgoing は確かめた順に呼ぶので、配り終えてから返します
  private val sink: Outgoing.Sink =
    new Outgoing.Sink {
      def sent(message: AclMessage): Unit = {
        engine.now(Sending.this.sent(message))
      }

      def route(message: AclMessage): Unit = {
        engine.now(router.route(message))
      }

      def route(message: AclMessage, receivers: Seq[AgentId]): Unit = {
        engine.now(router.deliver(message, receivers))
      }

      def undeliverable(
          message: AclMessage,
          receiver: AgentId,
          reason: String
      ): Unit = {
        engine.now(router.bounce(message, receiver, reason))
      }

      def warn(problem: String): Unit = {
        engine.warn(problem)
      }
    }
}
