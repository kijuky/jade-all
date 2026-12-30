package io.github.kijuky.jade.zio.mtp

import io.github.kijuky.jade.common.http.RawHttp
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import zio.Clock
import zio.Task
import zio.ZIO

import java.io.IOException
import java.io.InputStream
import java.net.InetSocketAddress
import java.net.Socket
import java.net.URI
import java.nio.charset.StandardCharsets
import java.util.Locale
import javax.net.ssl.SSLContext
import javax.net.ssl.SSLSocketFactory

/** HTTP の MTP でメッセージを送ります。受信は [[HttpReceiver]] です。
  *
  * JADE の応答は長さが無く、接続も閉じないので、HTTP のクライアントは使わずにソケットに直接書き、状態行だけを読んで閉じます。
  *
  * @param tls HTTPS の相手を確かめる設定です。無ければ、JVM の信頼する証明書で確かめます
  */
private[zio] final class HttpPost(tls: Option[SSLContext]) extends Mtp {
  private val TimeoutMillis = 30_000

  override def handles(address: TransportAddress): Boolean = {
    val lower = address.toLowerCase(Locale.ROOT)
    lower.startsWith("http:") || lower.startsWith("https:")
  }

  override def send(
      url: TransportAddress,
      to: AgentId,
      message: AclMessage
  ): Task[Unit] =
    for {
      uri <- ZIO.attempt(URI(url))
      date <- Clock.instant
      request = RawHttp.request(uri, to, message, date)
      line <-
        ZIO.scoped(
          ZIO
            .fromAutoCloseable(ZIO.attemptBlocking(connect(uri)))
            .flatMap(socket => ZIO.attemptBlocking(exchange(socket, request)))
        )
      status <-
        ZIO
          .fromOption(RawHttp.status(line))
          .orElseFail(IOException(s"answered $line"))
      _ <- ZIO.unless(status == 200)(ZIO.fail(IOException(s"answered $status")))
    } yield ()

  private def connect(uri: URI): Socket = {
    val socket =
      if (uri.getScheme != "https") Socket()
      else {
        tls
          .fold(SSLSocketFactory.getDefault)(_.getSocketFactory)
          .createSocket()
      }
    socket.connect(
      InetSocketAddress(uri.getHost, RawHttp.port(uri)),
      TimeoutMillis
    )
    socket.setSoTimeout(TimeoutMillis)
    socket
  }

  private def exchange(socket: Socket, request: Array[Byte]): String = {
    val output = socket.getOutputStream
    output.write(request)
    output.flush()
    readLine(socket.getInputStream)
  }

  private def readLine(input: InputStream): String = {
    val bytes =
      Iterator
        .continually(input.read())
        .takeWhile(byte => byte >= 0 && byte != '\n')
        .map(_.toByte)
        .toArray
    String(bytes, StandardCharsets.US_ASCII).trim
  }
}
