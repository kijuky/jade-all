package io.github.kijuky.jade.zio.jicp

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.jicp.codec.JicpExchange
import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.codec.JicpPacket
import io.github.kijuky.jade.common.jicp.protocol.Command
import scodec.bits.BitVector
import scodec.bits.ByteVector
import zio.Exit
import zio.Promise
import zio.Scope
import zio.Task
import zio.ZEnvironment
import zio.ZIO

import java.io.InputStream
import java.net.InetSocketAddress
import java.net.Socket
import java.net.SocketException
import scala.concurrent.Future

/** JICP のコマンドを、ソケットで送受信します。送るときは、コマンドごとに接続します。 */
private[zio] final class JicpSockets private (
    val address: Endpoint,
    security: Security,
    engine: ZioEngine
) extends JicpLink {
  private val TimeoutMillis = 30_000

  def call(to: Endpoint, command: Command): Future[Command] =
    engine.future(
      ZIO.scoped(
        ZIO
          .fromAutoCloseable(ZIO.attemptBlocking(connect(to)))
          .flatMap(socket => {
            ZIO.attemptBlocking({
              val output = socket.getOutputStream
              output.write(JicpExchange.request(command).encode.toArray)
              output.flush()
              JicpExchange.reply(JicpSockets.next(socket.getInputStream))
            })
          })
      )
    )

  // 受け付けのソケットは Scope で閉じます
  def close(): Future[Unit] =
    Future.unit

  private def connect(to: Endpoint): Socket = {
    val socket =
      security.containers.fold(Socket())(_.getSocketFactory.createSocket())
    socket.connect(
      InetSocketAddress(to.host.value, to.port.number),
      TimeoutMillis
    )
    socket.setSoTimeout(TimeoutMillis)
    socket
  }
}

private[zio] object JicpSockets {
  private val ChunkBytes = 64 * 1024

  /** `at` でコマンドの受け付けを始めます。`Scope` を閉じると、受け付けをやめ、開いている接続を切ります。
    *
    * コマンドのハンドラーは、後から [[JicpLink.Bind]] で渡します。渡すまでに届いたコマンドは、待たせます。
    */
  def open(
      at: Endpoint,
      security: Security,
      engine: ZioEngine
  ): ZIO[Scope, Throwable, (JicpSockets, JicpLink.Bind)] =
    for {
      handler <- Promise.make[Nothing, JicpLink.Handler]
      listener <- Listener.open(at, security)
      // 接続ごとのファイバーは、閉じ始めた Scope には足せないので、受け付けをやめるまで開いている Scope に入れます
      connections <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
      _ <-
        accept(listener, handler)
          .provideEnvironment(ZEnvironment(connections))
          .forever
          .forkScoped
      address = Endpoint(at.host, listener.port)
      link = JicpSockets(address, security, engine)
    } yield (
      link,
      handle => {
        engine.future(handler.succeed(handle).as(link))
      }
    )

  private def accept(
      listener: Listener,
      handler: Promise[Nothing, JicpLink.Handler]
  ): ZIO[Scope, Throwable, Unit] =
    listener.accept
      .flatMap(socket => serve(listener, socket, handler).forkScoped.unit)

  // 1 つの接続でコマンドが続けて来ることがあるので、届いた順に 1 つずつ答えます。
  // こちらからは切りません。返事を書く前に切れてしまうので、相手が切るのを待ちます
  private def serve(
      listener: Listener,
      socket: Socket,
      handler: Promise[Nothing, JicpLink.Handler]
  ): ZIO[Any, Nothing, Unit] =
    ZIO
      .scoped(
        listener
          .owned(socket)
          .flatMap(PacketReader.make)
          .flatMap(reader => {
            def loop: Task[Unit] =
              reader.next.flatMap(_.fold(ZIO.unit)(request => {
                answer(reader, handler, request) *> loop
              }))
            loop
          })
      )
      // 相手が接続を切っただけなら、ログに出力するほどではありません
      .catchAll({
        case closed: SocketException =>
          ZIO.logDebug(s"jicp connection closed: $closed")
        case error => ZIO.logWarning(s"jicp connection failed: $error")
      })

  private def answer(
      reader: PacketReader,
      handler: Promise[Nothing, JicpLink.Handler],
      request: JicpPacket
  ): Task[Unit] =
    handler.await
      .flatMap(handle => {
        ZIO.fromFuture(_ => handle(JicpExchange.command(request)))
      })
      .map(JicpExchange.response(request, _))
      .catchAll(error => {
        ZIO.logWarning(s"cannot handle a command: $error").as(
          JicpExchange.error(error)
        )
      })
      .flatMap(reader.write)

  /** 枠が 1 つそろうまで読みます。 */
  def next(input: InputStream): JicpPacket = {
    val packets =
      Iterator
        .continually({
          val buffer = Array.ofDim[Byte](ChunkBytes)
          val count = input.read(buffer)
          if (count < 0) sys.error("the connection closed before a reply")
          ByteVector(buffer, 0, count)
        })
        .scanLeft((BitVector.empty, Vector.empty[JicpPacket]))({
          case ((rest, _), chunk) => JicpPacket.feed(rest, chunk)
        })
        .map((_, found) => found)
        .find(_.nonEmpty)
    packets.flatMap(_.headOption).getOrElse(sys.error("no reply"))
  }
}
