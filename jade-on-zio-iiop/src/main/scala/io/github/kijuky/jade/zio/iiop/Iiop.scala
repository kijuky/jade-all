package io.github.kijuky.jade.zio.iiop

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.iiop.common.IiopOrb
import io.github.kijuky.jade.zio.mtp.Mtp
import io.github.kijuky.jade.zio.mtp.MtpProvider
import zio.Clock
import zio.Runtime
import zio.Task
import zio.UIO
import zio.Unsafe
import zio.ZIO

/** IIOP の MTP（FIPA SC00075）です。[[io.github.kijuky.jade.zio.ZioPlatform.install]] に渡して足します。 */
object Iiop {

  /** `at` で待ち受けます。ポートが `Port.Any` なら、空いているポートを使います。 */
  def at(at: Endpoint): MtpProvider =
    inbound => {
      for {
        runtime <- ZIO.runtime[Any]
        orb <-
          ZIO.acquireRelease(
            ZIO.attemptBlocking(open(at, inbound, runtime))
          )(opened => ZIO.attemptBlocking(opened.close()).ignore)
      } yield (IiopMtp(orb), orb.address)
    }

  // ORB は、届いたメッセージを自分のスレッドで渡します。配り終えるまで待たせて、届いた順番を保ちます
  private def open(
      at: Endpoint,
      inbound: (AclMessage, Seq[AgentId]) => UIO[Unit],
      runtime: Runtime[Any]
  ): IiopOrb = {
    def now(effect: UIO[Unit]): Unit =
      Unsafe.unsafely(runtime.unsafe.run(effect).getOrThrowFiberFailure())
    IiopOrb.open(
      at,
      (message, to) => now(inbound(message, to)),
      problem => now(ZIO.logWarning(problem))
    )
  }
}

/** IIOP の MTP です。ORB の呼び出しは待つので、待ってよいスレッドで動かします。 */
private final class IiopMtp(orb: IiopOrb) extends Mtp {

  override def handles(address: TransportAddress): Boolean =
    IiopOrb.handles(address)

  override def send(
      address: TransportAddress,
      to: AgentId,
      message: AclMessage
  ): Task[Unit] =
    Clock.instant.flatMap(now => {
      ZIO.attemptBlocking(orb.send(address, to, message, now))
    })
}
