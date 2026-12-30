// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.frontend

import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.jicp.codec.JicpPacket
import io.github.kijuky.jade.common.jicp.codec.PacketType
import io.github.kijuky.jade.common.model.MediatorId
import io.github.kijuky.jade.common.model.SessionId
import io.github.kijuky.jade.common.runtime.Engine

import java.nio.charset.StandardCharsets
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** FrontEnd との接続で、何を返すかを決めます。接続の読み書きは、実行環境が受け持ちます。 */
private[jade] final class FrontEndReplies(
    host: Host,
    val sessions: FrontEndSessions
)(using engine: Engine) {
  private given ExecutionContext = engine.executionContext

  /** JADE の `JICPProtocol.NOT_FOUND_ERROR` です。FrontEnd は、この文言で BackEnd の作り直しを始めます。 */
  val notFound: JicpPacket =
    JicpPacket(
      PacketType.Error,
      0,
      "Not-found".getBytes(StandardCharsets.ISO_8859_1)
    )

  /** 再接続した接続の、始めの応答です。 */
  val ack: JicpPacket =
    response(FrontEndReplies.HandshakeSession, host.value)

  /** BackEnd を作って、その名前などを返す、始めの応答です。 */
  def created(request: JicpPacket): Future[(MediatorId, JicpPacket)] =
    sessions
      .start(request)
      .map((id, session) => {
        val answer =
          session.backEnd.properties :+ ("mediator-id" -> id) :+
            ("local-host" -> host.value)
        val text = answer.map((key, value) => s"$key=$value").mkString("#")
        (id, response(FrontEndReplies.HandshakeSession, text))
      })

  /** 再接続した接続の役目です。 */
  def connected(request: JicpPacket): FrontEndReplies.Connection = {
    val id = request.recipient.getOrElse(MediatorId(""))
    sessions
      .get(id)
      .fold(FrontEndReplies.Connection.Unknown)(session => {
        if ((request.info & JicpPacket.Terminated) != 0) {
          sessions.end(id)
          FrontEndReplies.Connection.Ended
        } else if (request.data.headOption.contains(1.toByte))
          FrontEndReplies.Connection.Downward(id, session)
        else FrontEndReplies.Connection.Upward(id)
      })
  }

  /** コマンドを送る側の接続が切れました。SYNCH を送り直し、再接続されなければ、コンテナーを閉じます。 */
  def detached(
      id: MediatorId,
      session: FrontEndSession,
      pipe: Downstream.Pipe
  ): Unit = {
    session.downstream.detach(pipe)
    // SYNCH の返事は届かないかもしれないので、送り直します
    if (session.synch.getAndSet(None).isDefined)
      sessions.synchLater(id, session)
    val disconnection = session.disconnections.incrementAndGet()
    engine.after(session.grace)(Future({
      // 作り直されたコンテナーは、閉じません
      if (
        session.disconnections.get() == disconnection &&
        !session.downstream.attached && sessions.get(id).contains(session)
      ) sessions.end(id)
    }))
    ()
  }

  /** FrontEnd のコマンドに答えます。終了の通知には、返事をしません。 */
  def serve(id: MediatorId, request: JicpPacket): Future[Option[JicpPacket]] = {
    def reply(data: Array[Byte]) =
      Some(JicpPacket(PacketType.Response, 0, data, request.session, None))
    if ((request.info & JicpPacket.Terminated) != 0) {
      sessions.end(id)
      Future.successful(None)
    } else if (request.packetType == PacketType.KeepAlive)
      Future.successful(reply(Array.emptyByteArray))
    else
      sessions
        .get(id)
        .fold[Future[Option[JicpPacket]]](Future.successful(None))(session => {
          Future
            .delegate(session.backEnd.handle(FrontCommand.decode(request.data)))
            .recover(error => FrontCommand.refused(error.toString))
            .map(answer => reply(FrontCommand.encode(answer)))
        })
  }

  private def response(session: SessionId, text: String): JicpPacket =
    JicpPacket(
      PacketType.Response,
      0,
      text.getBytes(StandardCharsets.ISO_8859_1),
      Some(session),
      None
    )
}

private[jade] object FrontEndReplies {

  // 接続の始めの応答に付ける番号です
  private val HandshakeSession = SessionId(31)

  /** 再接続した接続が、何をするかです。 */
  enum Connection {

    /** 知らない BackEnd です。[[FrontEndReplies.notFound]] を返して閉じます。 */
    case Unknown

    /** FrontEnd が終えました。何も返さずに閉じます。 */
    case Ended

    /** BackEnd から FrontEnd へコマンドを送る接続です。応答は SYNCH のものだけを見ます。 */
    case Downward(id: MediatorId, session: FrontEndSession)

    /** FrontEnd から BackEnd へコマンドを送る接続です。 */
    case Upward(id: MediatorId)
  }
}
