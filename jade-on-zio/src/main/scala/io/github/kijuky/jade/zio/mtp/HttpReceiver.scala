package io.github.kijuky.jade.zio.mtp

import com.sun.net.httpserver.HttpExchange
import com.sun.net.httpserver.HttpServer
import com.sun.net.httpserver.HttpsConfigurator
import com.sun.net.httpserver.HttpsParameters
import com.sun.net.httpserver.HttpsServer
import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.http.HttpMessage
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import zio.Runtime
import zio.Scope
import zio.UIO
import zio.Unsafe
import zio.ZIO

import java.net.InetSocketAddress
import java.util.concurrent.Executors
import javax.net.ssl.SSLContext

/** HTTP の MTP（FIPA SC00084）のエンドポイントです。`/acc` に届いたリクエストから、メッセージを取り出します。
  *
  * `SSLContext` で HTTPS にできるように、JDK の HTTP サーバーを使います。リクエストは仮想スレッドで受け、ZIO で配ります。
  */
private[zio] object HttpReceiver {
  private val MaxBodyBytes = 10 * 1024 * 1024

  /** 受け付けを始めます。`security.mtp` があれば HTTPS です。`Scope` を閉じると、受け付けをやめます。
    *
    * @param onMessage 届いたメッセージと、エンベロープの宛先
    * @return ほかのプラットフォームがメッセージを送ってくる URL
    */
  def bind(
      at: Endpoint,
      security: Security,
      onMessage: (AclMessage, Seq[AgentId]) => UIO[Unit]
  ): ZIO[Scope, Throwable, TransportAddress] =
    for {
      runtime <- ZIO.runtime[Any]
      server <-
        ZIO.acquireRelease(
          ZIO.attemptBlocking(start(at, security, runtime, onMessage))
        )(server => ZIO.attemptBlocking(server.stop(0)).ignore)
      scheme = if (security.mtp.isDefined) "https" else "http"
      port = server.getAddress.getPort
    } yield TransportAddress(s"$scheme://${at.host.value}:$port/acc")

  private def start(
      at: Endpoint,
      security: Security,
      runtime: Runtime[Any],
      onMessage: (AclMessage, Seq[AgentId]) => UIO[Unit]
  ): HttpServer = {
    val address = InetSocketAddress(at.host.value, at.port.number)
    val server =
      security.mtp.fold(HttpServer.create(address, 0))(context => {
        val secured = HttpsServer.create(address, 0)
        secured.setHttpsConfigurator(configurator(context, security))
        secured
      })
    server.createContext(
      "/acc",
      exchange => {
        Unsafe.unsafely(runtime.unsafe.run(receive(exchange, onMessage)))
        ()
      }
    )
    server.setExecutor(Executors.newVirtualThreadPerTaskExecutor())
    server.start()
    server
  }

  private def configurator(
      context: SSLContext,
      security: Security
  ): HttpsConfigurator =
    new HttpsConfigurator(context) {
      override def configure(parameters: HttpsParameters): Unit = {
        val engine = security.engine(context, false)
        parameters.setSSLParameters(engine.getSSLParameters)
      }
    }

  private def receive(
      exchange: HttpExchange,
      onMessage: (AclMessage, Seq[AgentId]) => UIO[Unit]
  ): UIO[Unit] =
    read(exchange)
      .flatMap(body => {
        val kind = Option(exchange.getRequestHeaders.getFirst("Content-Type"))
        ZIO.fromEither(HttpMessage.decode(kind, body))
      })
      .foldZIO(
        error => {
          ZIO.logWarning(s"rejected a message: $error").as(400)
        },
        (message, to) => onMessage(message, to).as(200)
      )
      .flatMap(status => answer(exchange, status))

  private def read(exchange: HttpExchange): ZIO[Any, String, Array[Byte]] =
    if (exchange.getRequestMethod != "POST") ZIO.fail("expected POST")
    else {
      ZIO
        .attemptBlocking(exchange.getRequestBody.readNBytes(MaxBodyBytes + 1))
        .mapError(_.toString)
        .filterOrFail(_.length <= MaxBodyBytes)("the message is too large")
    }

  private def answer(exchange: HttpExchange, status: Int): UIO[Unit] =
    ZIO
      .attemptBlocking({
        exchange.sendResponseHeaders(status, -1)
        exchange.close()
      })
      .ignore
}
