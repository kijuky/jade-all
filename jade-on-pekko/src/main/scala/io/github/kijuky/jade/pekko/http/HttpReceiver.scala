package io.github.kijuky.jade.pekko.http

import io.github.kijuky.jade.common.http.HttpMessage
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import org.apache.pekko.actor.typed.ActorSystem
import org.apache.pekko.http.scaladsl.model.HttpRequest
import org.apache.pekko.http.scaladsl.model.HttpResponse
import org.apache.pekko.http.scaladsl.model.Multipart
import org.apache.pekko.http.scaladsl.model.StatusCodes
import org.apache.pekko.http.scaladsl.unmarshalling.Unmarshal
import org.apache.pekko.stream.Materializer

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.duration.*

/** HTTP で届いたリクエストから、メッセージを取り出します。 */
private[http] final class HttpReceiver(
    onMessage: (AclMessage, Seq[AgentId]) => Unit,
    onError: String => Unit
)(using system: ActorSystem[?], materializer: Materializer) {
  private given ExecutionContext = system.executionContext

  private val maxBodyBytes = 10L * 1024 * 1024

  def receive(request: HttpRequest): Future[HttpResponse] =
    if (request.uri.path.toString != "/acc") {
      request.discardEntityBytes()
      Future.successful(HttpResponse(StatusCodes.NotFound))
    } else {
      Unmarshal(request.entity.withSizeLimit(maxBodyBytes))
        .to[Multipart.General]
        .flatMap(_.toStrict(30.seconds))
        .map(multipart => {
          HttpMessage.decode(multipart.strictParts.map(_.entity.data.toArray))
        })
        .recover(error => Left(error.toString))
        .map(
          _.fold(
            error => {
              onError(s"rejected a message: $error")
              HttpResponse(StatusCodes.BadRequest)
            },
            (message, to) => {
              onMessage(message, to)
              HttpResponse(StatusCodes.OK)
            }
          )
        )
    }
}
