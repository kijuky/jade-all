package io.github.kijuky.jade.zio.jicp

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.zio.ZioTesting
import zio.Exit
import zio.Promise
import zio.Scope
import zio.Task
import zio.ZEnvironment
import zio.ZIO

import java.io.IOException
import java.net.InetSocketAddress
import java.net.Socket
import java.net.SocketTimeoutException
import scala.concurrent.Future

/** JICP の受け付けを閉じるときの、接続の扱いです。 */
class JicpSocketsSuite extends munit.FunSuite {
  private val Rounds = 300
  private val Clients = 4

  test("閉じるのと同時に受け付けた接続も切り、相手を待たせ続けない") {
    val waiting =
      ZioTesting.run(
        // 1 つ見つかれば十分です
        ZIO.foldLeft(1 to Rounds)(0)((found, _) => {
          if (found > 0) ZIO.succeed(found) else round
        })
      )
    assertEquals(waiting, 0)
  }

  // 受け付けを閉じながら接続して、切られないまま残った接続を数えます
  private def round: Task[Int] =
    for {
      engine <- ZioEngine.make
      scope <- Scope.make
      opened <-
        JicpSockets
          .open(Endpoint.loopback(Port.Any), Security.none, engine)
          .provideEnvironment(ZEnvironment(scope))
      (sockets, bind) = opened
      _ <- ZIO.fromFuture(_ => bind(_ => Future.never))
      connecting <- Promise.make[Nothing, Unit]
      clients <-
        ZIO
          .foreachPar(1 to Clients)(_ => {
            connecting.succeed(()) *>
              ZIO.attemptBlocking(leftWaiting(sockets.address))
          })
          .fork
      _ <- connecting.await
      _ <- scope.close(Exit.unit)
      left <- clients.join
    } yield left.count(identity)

  /** 接続して送り、切られるまで待ちます。切られないままなら `true` です。 */
  private def leftWaiting(address: Endpoint): Boolean = {
    val socket = Socket()
    try {
      socket.connect(
        InetSocketAddress(address.host.value, address.port.number)
      )
      socket.setSoTimeout(1000)
      // 何か送らないと、OS が、受け付ける前に閉じたことを知らせないことがあります
      socket.getOutputStream.write(0)
      socket.getInputStream.read()
      false
    } catch {
      case _: SocketTimeoutException => true
      case _: IOException            => false
    } finally socket.close()
  }
}
