package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Security
import org.apache.pekko.actor.typed.ActorSystem
import org.apache.pekko.stream.scaladsl.Source
import org.apache.pekko.stream.scaladsl.Tcp

import scala.concurrent.Future

/** コンテナー間の通信の待ち受けです。 */
private[pekko] object Listening {

  /** `security.containers` があれば TLS で待ち受けます。 */
  def on(security: Security, at: Endpoint)(using
      system: ActorSystem[?]
  ): Source[Tcp.IncomingConnection, Future[Tcp.ServerBinding]] = {
    val host = at.host.value
    val port = at.port.number
    security.containers.fold(Tcp(system).bind(host, port))(context => {
      Tcp(system).bindWithTls(
        host,
        port,
        () => {
          security.engine(context, false)
        }
      )
    })
  }
}
