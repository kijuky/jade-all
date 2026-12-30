package io.github.kijuky.jade.zio.jicp

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import zio.Scope
import zio.Task
import zio.UIO
import zio.ZIO

import java.net.InetAddress
import java.net.ServerSocket
import java.net.Socket
import java.util.concurrent.ConcurrentHashMap
import javax.net.ssl.SSLServerSocket
import scala.jdk.CollectionConverters.*

/** 接続を受け付けます。閉じると、受け付けた接続をすべて切ります。
  *
  * 受け付けをやめるのと同時に来た接続は、受け取り手が居ません。切らないと、JADE は返事を待ち続けて止まります。
  */
private[zio] final class Listener private (server: ServerSocket) {
  private val accepted = ConcurrentHashMap.newKeySet[Socket]()

  def port: Port =
    Port(server.getLocalPort)

  /** 次の接続です。中断すると、受け付けをやめます。 */
  def accept: Task[Socket] =
    ZIO.attemptBlockingCancelable({
      val socket = server.accept()
      accepted.add(socket)
      // 閉じる処理が `accepted` を見た後に足したなら、こちらで切ります
      if (server.isClosed) socket.close()
      socket
    })(ZIO.succeed(server.close()))

  /** `accept` で受け付けた接続を使い、使い終えると切ります。 */
  def owned(socket: Socket): ZIO[Scope, Nothing, Socket] =
    ZIO.acquireRelease(ZIO.succeed(socket))(_ => {
      ZIO.succeed({
        accepted.remove(socket)
        socket.close()
      })
    })

  private def close: UIO[Unit] =
    ZIO.succeed({
      server.close()
      accepted.asScala.foreach(_.close())
    })
}

private[zio] object Listener {
  private val Backlog = 50

  /** `at` で待ち受けます。`security.containers` があれば TLS です。 */
  def open(
      at: Endpoint,
      security: Security
  ): ZIO[Scope, Throwable, Listener] =
    ZIO.acquireRelease(ZIO.attemptBlocking(Listener(listen(at, security))))(
      _.close
    )

  private def listen(at: Endpoint, security: Security): ServerSocket = {
    val host = InetAddress.getByName(at.host.value)
    security.containers.fold(ServerSocket(at.port.number, Backlog, host))(
      context => {
        val server =
          context.getServerSocketFactory
            .createServerSocket(at.port.number, Backlog, host)
            .asInstanceOf[SSLServerSocket]
        server.setNeedClientAuth(security.requireClientCertificate)
        server
      }
    )
  }
}
