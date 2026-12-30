package io.github.kijuky.jade.pekko.http

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.delivery.Outboxes
import io.github.kijuky.jade.common.http.HttpMessage
import io.github.kijuky.jade.common.http.Multipart as MimeMultipart
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.pekko.assembly.Addresses
import io.github.kijuky.jade.pekko.assembly.Scope
import org.apache.pekko.actor.typed.ActorSystem
import org.apache.pekko.http.scaladsl.ConnectionContext
import org.apache.pekko.http.scaladsl.Http
import org.apache.pekko.http.scaladsl.model.ContentType
import org.apache.pekko.http.scaladsl.model.HttpEntity
import org.apache.pekko.http.scaladsl.model.HttpMethods
import org.apache.pekko.http.scaladsl.model.HttpRequest
import org.apache.pekko.http.scaladsl.model.MediaTypes
import org.apache.pekko.http.scaladsl.model.Multipart
import org.apache.pekko.http.scaladsl.model.Uri
import org.apache.pekko.pattern
import org.apache.pekko.stream.Materializer
import org.apache.pekko.stream.scaladsl.Sink
import org.apache.pekko.stream.scaladsl.Source

import java.time.Clock
import java.util.concurrent.TimeoutException
import javax.net.ssl.SSLContext
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.duration.*

/** FIPA の HTTP 転送（SC00084）でメッセージを送受信します。受信は [[HttpReceiver]] です。
  */
private[pekko] final class HttpTransport private (
    val address: TransportAddress,
    binding: Http.ServerBinding,
    tls: Option[SSLContext]
)(using scope: Scope, clock: Clock) {
  private val system = scope.system
  private given ExecutionContext = system.executionContext
  private given Materializer = scope.materializer
  private given ActorSystem[?] = system

  private val outboxes = Outboxes(scope.engine)

  /** `urls` を順に試し、どれにも送れなければ、理由を `onFailure` に渡します。 */
  def send(urls: Seq[TransportAddress], to: AgentId, message: AclMessage)(
      onFailure: String => Unit
  ): Unit = {
    // 同じ相手への送信は、順番を保ちます
    outboxes.execute(to.name, onFailure)(() => {
      Addresses
        .firstDelivered(urls)(url => {
          post(TransportAddress(url), to, message).map(status => {
            Option.when(status != 200)(s"$url answered $status")
          })
        })
        .map(_.foreach(onFailure))
    })
  }

  def close(): Future[Unit] =
    outboxes
      .close()
      .flatMap(_ => binding.terminate(3.seconds))
      .map(_ => ())

  private def part(
      contentType: String,
      content: Array[Byte]
  ): Multipart.General.BodyPart.Strict = {
    val parsed =
      ContentType
        .parse(contentType)
        .fold(errors => sys.error(errors.mkString), identity)
    Multipart.General.BodyPart.Strict(HttpEntity(parsed, content))
  }

  private def post(
      url: TransportAddress,
      to: AgentId,
      message: AclMessage
  ): Future[Int] = {
    val boundary = MimeMultipart.newBoundary()
    val multipart =
      Multipart.General.Strict(
        MediaTypes.`multipart/mixed`,
        HttpMessage
          .encode(to, message, clock.instant())
          .map(part)
      )
    val uri = Uri(url)
    val request =
      HttpRequest(
        method = HttpMethods.POST,
        uri = uri.toRelative,
        entity = multipart.toEntity(boundary)
      )
    // JADE の応答は長さが無く、接続も閉じないので、本文は読まずに打ち切ります。
    // 打ち切った接続を使い回すと次の送信が失敗するので、接続プールは使わず、毎回つなぎます
    val builder =
      Http()
        .connectionTo(uri.authority.host.address)
        .toPort(uri.effectivePort)
    // 指定が無ければ、JVM の信頼する証明書で確かめます
    val connection =
      if (uri.scheme != "https") builder.http()
      else {
        tls.fold(builder.https())(context => {
          builder
            .withCustomHttpsConnectionContext(
              ConnectionContext.httpsClient(context)
            )
            .https()
        })
      }
    val response =
      Source
        .single(request)
        .via(connection)
        .runWith(Sink.head)
        .map(response => {
          response.entity.dataBytes.runWith(Sink.cancelled)
          response.status.intValue
        })
    val timeout =
      pattern.after(30.seconds, system.classicSystem.scheduler)(
        Future.failed(TimeoutException("no response"))
      )
    Future.firstCompletedOf(Seq(response, timeout))
  }
}

private[pekko] object HttpTransport {

  /** 受け付けを始めます。`security.mtp` があれば、HTTPS で受け付けます。
    *
    * @param onMessage 届いたメッセージと、そのうちこのプラットフォームに配る宛先
    */
  def bind(
      at: Endpoint,
      onMessage: (AclMessage, Seq[AgentId]) => Unit,
      onError: String => Unit,
      security: Security
  )(using scope: Scope, clock: Clock): Future[HttpTransport] = {
    given system: ActorSystem[?] = scope.system
    given Materializer = scope.materializer
    val receiver = HttpReceiver(onMessage, onError)
    val server =
      Http()
        .newServerAt(at.host.value, at.port.number)
        .withMaterializer(scope.materializer)
    val secured =
      security.mtp.fold(server)(context => {
        server.enableHttps(
          ConnectionContext.httpsServer(() => security.engine(context, false))
        )
      })
    val scheme = if (security.mtp.isDefined) "https" else "http"
    secured
      .bind(receiver.receive)
      .map(binding => {
        val address =
          s"$scheme://${at.host.value}:${binding.localAddress.getPort}/acc"
        HttpTransport(TransportAddress(address), binding, security.mtp)
      })(using system.executionContext)
  }
}
