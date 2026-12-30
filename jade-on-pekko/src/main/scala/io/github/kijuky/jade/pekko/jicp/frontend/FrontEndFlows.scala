// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.pekko.jicp.frontend

import io.github.kijuky.jade.common.jicp.codec.JicpPacket
import io.github.kijuky.jade.common.jicp.codec.PacketType
import io.github.kijuky.jade.common.jicp.frontend.Downstream
import io.github.kijuky.jade.common.jicp.frontend.FrontEndReplies
import io.github.kijuky.jade.common.jicp.frontend.FrontEndSession
import io.github.kijuky.jade.common.model.MediatorId
import io.github.kijuky.jade.pekko.jicp.codec.frame
import io.github.kijuky.jade.pekko.jicp.codec.framing
import org.apache.pekko.actor.typed.ActorSystem
import org.apache.pekko.stream.BoundedSourceQueue
import org.apache.pekko.stream.QueueOfferResult
import org.apache.pekko.stream.scaladsl.Flow
import org.apache.pekko.stream.scaladsl.Sink
import org.apache.pekko.stream.scaladsl.Source
import org.apache.pekko.util.ByteString
import scodec.bits.ByteVector

import scala.concurrent.ExecutionContext

/** FrontEnd との 1 本の接続の、やりとりです。何を返すかは [[FrontEndReplies]] が決めます。 */
private[jicp] final class FrontEndFlows(replies: FrontEndReplies)(using
    system: ActorSystem[?]
) {
  private given ExecutionContext = system.executionContext

  // コマンドを送る側の接続です。切れたら、再接続されるのを待ちます
  private def downward(
      id: MediatorId,
      session: FrontEndSession
  ): Flow[JicpPacket, ByteString, ?] = {
    val (queue, commands) = Source.queue[ByteString](1000).preMaterialize()
    val pipe = FrontEndFlows.Pipe(queue)
    session.downstream.attach(pipe)
    val closed =
      Sink.onComplete[JicpPacket](_ => replies.detached(id, session, pipe))
    Flow.fromSinkAndSourceCoupled(
      Flow[JicpPacket]
        .wireTap(replies.sessions.answered(id, session, _))
        .to(closed),
      Source.single(replies.ack.frame).concat(commands)
    )
  }

  // 依頼に答えたあとも、同じ接続で FrontEnd のコマンドを受けます
  private def upward(
      id: MediatorId,
      first: JicpPacket
  ): Flow[JicpPacket, ByteString, ?] =
    Flow[JicpPacket]
      .mapAsync(1)(replies.serve(id, _))
      .mapConcat(_.map(_.frame).toList)
      .prepend(Source.single(first.frame))

  private def created(request: JicpPacket): Flow[JicpPacket, ByteString, ?] =
    Flow.futureFlow(
      replies.created(request).map(upward)
    )

  private def connected(
      request: JicpPacket
  ): Flow[JicpPacket, ByteString, ?] =
    replies.connected(request) match {
      case FrontEndReplies.Connection.Unknown =>
        Flow.fromSinkAndSource(
          Sink.ignore,
          Source.single(replies.notFound.frame)
        )
      case FrontEndReplies.Connection.Ended =>
        Flow.fromSinkAndSource(Sink.ignore, Source.empty)
      case FrontEndReplies.Connection.Downward(id, session) =>
        downward(id, session)
      case FrontEndReplies.Connection.Upward(id) => upward(id, replies.ack)
    }

  val flow: Flow[ByteString, ByteString, ?] =
    framing
      .prefixAndTail(1)
      .flatMapConcat((first, rest) => {
        first.headOption.fold(Source.empty[ByteString])(request => {
          val handler =
            if (request.packetType == PacketType.CreateMediator)
              created(request)
            else connected(request)
          rest.via(handler)
        })
      })
      .recover(error => {
        system.log.warn(s"a front end connection failed: $error")
        ByteString.empty
      })
}

private[jicp] object FrontEndFlows {

  /** Pekko Streams の送るインターフェースです。 */
  private final class Pipe(queue: BoundedSourceQueue[ByteString])
      extends Downstream.Pipe {

    def offer(frame: ByteVector): Boolean =
      queue.offer(ByteString(frame.toArray)) == QueueOfferResult.Enqueued

    def complete(): Unit = {
      queue.complete()
    }
  }
}
