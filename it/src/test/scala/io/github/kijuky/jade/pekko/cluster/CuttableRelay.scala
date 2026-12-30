package io.github.kijuky.jade.pekko.cluster

import io.github.kijuky.jade.common.Port
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.stream.KillSwitches
import org.apache.pekko.stream.SharedKillSwitch
import org.apache.pekko.stream.scaladsl.Flow
import org.apache.pekko.stream.scaladsl.Sink
import org.apache.pekko.stream.scaladsl.Tcp
import org.apache.pekko.util.ByteString

import java.util.concurrent.atomic.AtomicReference

/** `target` への接続を中継して、途中で切れるようにします。 */
class CuttableRelay(target: Port) extends AutoCloseable {
  private given system: ActorSystem = ActorSystem("relay")

  private val switch = AtomicReference(KillSwitches.shared("first"))

  private def through: Flow[ByteString, ByteString, ?] = {
    val current: SharedKillSwitch = switch.get()
    Flow[ByteString]
      .via(current.flow)
      .via(Tcp(system).outgoingConnection("127.0.0.1", target.number))
      .via(current.flow)
  }

  private val binding =
    ContainerTools.await(
      Tcp(system)
        .bind("127.0.0.1", 0)
        .to(Sink.foreach(incoming => {
          incoming.handleWith(through)
          ()
        }))
        .run()
    )

  val port: Port = Port(binding.localAddress.getPort)

  /** 今ある接続をすべて切ります。新しい接続は受け付けます。 */
  def cut(): Unit = {
    switch.getAndSet(KillSwitches.shared("next")).shutdown()
  }

  override def close(): Unit = {
    system.terminate()
    ()
  }
}
