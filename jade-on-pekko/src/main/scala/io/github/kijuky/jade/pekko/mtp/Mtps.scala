package io.github.kijuky.jade.pekko.mtp

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.pekko.assembly.Scope
import org.apache.pekko.actor.typed.ActorSystem

import java.time.Clock
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** プラットフォームに足した MTP の集まりです。 */
private[pekko] final class Mtps(
    inbound: (AclMessage, Seq[AgentId]) => Unit,
    warn: String => Unit
)(using scope: Scope, clock: Clock) {
  private given system: ActorSystem[?] = scope.system
  private given ExecutionContext = system.executionContext

  private val installed = AtomicReference(Vector.empty[Mtp])

  def install(provider: MtpProvider): Future[TransportAddress] =
    provider
      .open(MtpContext(inbound, warn, system, scope.materializer, clock))
      .map((mtp, address) => {
        installed.updateAndGet(_ :+ mtp)
        address
      })

  /** `addresses` に送れる MTP があれば、それで送ります。無ければ `false` です。 */
  def send(addresses: Seq[TransportAddress], to: AgentId, message: AclMessage)(
      onFailure: String => Unit
  ): Boolean =
    installed
      .get()
      .map(mtp => (mtp, addresses.filter(mtp.handles)))
      .find((_, usable) => usable.nonEmpty)
      .fold(false)((mtp, usable) => {
        mtp.send(usable, to, message)(onFailure)
        true
      })

  def close(): Future[Unit] =
    Future.traverse(installed.get())(_.close()).map(_ => ())
}
