package io.github.kijuky.jade.pekko.iiop

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.delivery.Outboxes
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.iiop.common.IiopOrb
import io.github.kijuky.jade.pekko.assembly.Addresses
import io.github.kijuky.jade.pekko.assembly.PekkoEngine
import io.github.kijuky.jade.pekko.mtp.Mtp
import io.github.kijuky.jade.pekko.mtp.MtpContext
import org.apache.pekko.actor.typed.ActorSystem
import org.apache.pekko.actor.typed.DispatcherSelector

import java.time.Clock
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** IIOP の MTP です。ORB の呼び出しは待つので、待ってよい dispatcher で動かします。 */
private[iiop] final class IiopMtp private (orb: IiopOrb)(using
    system: ActorSystem[?],
    clock: Clock
) extends Mtp {
  private val blocking: ExecutionContext =
    system.dispatchers.lookup(DispatcherSelector.blocking())

  private given ExecutionContext = system.executionContext

  private val outboxes = Outboxes(PekkoEngine(system))

  override def handles(address: TransportAddress): Boolean =
    IiopOrb.handles(address)

  override def send(
      addresses: Seq[TransportAddress],
      to: AgentId,
      message: AclMessage
  )(onFailure: String => Unit): Unit = {
    // 同じ相手への送信は、順番を保ちます
    outboxes.execute(to.name, onFailure)(() => {
      Addresses
        .firstDelivered(addresses)(address => {
          Future(
            orb.send(TransportAddress(address), to, message, clock.instant())
          )(using blocking).map(_ => None)
        })
        .map(_.foreach(onFailure))
    })
  }

  override def close(): Future[Unit] =
    outboxes
      .close()
      .flatMap(_ => Future(orb.close())(using blocking))
}

private[iiop] object IiopMtp {

  def open(
      at: Endpoint,
      context: MtpContext
  ): Future[(Mtp, TransportAddress)] = {
    val blocking =
      context.system.dispatchers.lookup(DispatcherSelector.blocking())
    Future {
      val orb = IiopOrb.open(at, context.inbound, context.warn)
      val mtp = IiopMtp(orb)(using context.system, context.clock)
      (mtp, orb.address)
    }(using blocking)
  }
}
