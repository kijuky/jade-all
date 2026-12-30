// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.zio.frontend

import io.github.kijuky.jade.common.jicp.codec.JicpPacket
import io.github.kijuky.jade.common.jicp.codec.PacketType
import io.github.kijuky.jade.common.jicp.frontend.Downstream
import io.github.kijuky.jade.common.jicp.frontend.FrontEndReplies
import io.github.kijuky.jade.common.jicp.frontend.FrontEndSession
import io.github.kijuky.jade.common.model.MediatorId
import io.github.kijuky.jade.zio.jicp.Listener
import io.github.kijuky.jade.zio.jicp.PacketReader
import scodec.bits.ByteVector
import zio.Scope
import zio.Task
import zio.UIO
import zio.ZIO

import java.net.Socket
import java.util.concurrent.ArrayBlockingQueue

/** FrontEnd との接続を、ソケットで受けます。何を返すかは [[FrontEndReplies]] が決めます。 */
private[zio] final class FrontEndSockets(replies: FrontEndReplies) {

  /** 受け付けを続けます。`Scope` を閉じると、開いている接続も切ります。 */
  def accept(listener: Listener): ZIO[Scope, Throwable, Nothing] =
    listener.accept
      .flatMap(socket => connection(listener, socket).forkScoped)
      .forever

  private def connection(listener: Listener, socket: Socket): UIO[Unit] =
    ZIO
      .scoped(
        listener
          .owned(socket)
          .flatMap(PacketReader.make)
          .flatMap(reader => {
            reader.next.flatMap(_.fold(ZIO.unit)(request => {
              if (request.packetType == PacketType.CreateMediator)
                created(reader, request)
              else connected(reader, socket, request)
            }))
          })
      )
      .catchAll(error => {
        ZIO.logWarning(s"a front end connection failed: $error")
      })

  private def created(reader: PacketReader, request: JicpPacket): Task[Unit] =
    ZIO
      .fromFuture(_ => replies.created(request))
      .flatMap((id, answer) => upward(reader, id, answer))

  private def connected(
      reader: PacketReader,
      socket: Socket,
      request: JicpPacket
  ): ZIO[Scope, Throwable, Unit] =
    replies.connected(request) match {
      case FrontEndReplies.Connection.Unknown =>
        reader.write(replies.notFound)
      case FrontEndReplies.Connection.Ended                 => ZIO.unit
      case FrontEndReplies.Connection.Downward(id, session) =>
        downward(reader, socket, id, session)
      case FrontEndReplies.Connection.Upward(id) =>
        upward(reader, id, replies.ack)
    }

  // 依頼に答えたあとも、同じ接続で FrontEnd のコマンドを受けます
  private def upward(
      reader: PacketReader,
      id: MediatorId,
      first: JicpPacket
  ): Task[Unit] = {
    def loop: Task[Unit] =
      reader.next.flatMap(_.fold(ZIO.unit)(request => {
        ZIO
          .fromFuture(_ => replies.serve(id, request))
          .flatMap(_.fold(ZIO.unit)(reader.write)) *> loop
      }))
    reader.write(first) *> loop
  }

  // コマンドを送る側の接続です。応答は SYNCH のものだけを見ます。切れたら、再接続されるのを待ちます
  private def downward(
      reader: PacketReader,
      socket: Socket,
      id: MediatorId,
      session: FrontEndSession
  ): ZIO[Scope, Throwable, Unit] = {
    val pipe = FrontEndSockets.Pipe()
    def loop: Task[Unit] =
      reader.next.flatMap(_.fold(ZIO.unit)(packet => {
        ZIO.succeed(replies.sessions.answered(id, session, packet)) *> loop
      }))
    pipe.offer(replies.ack.encode)
    session.downstream.attach(pipe)
    pipe.drain(socket).forkScoped *>
      loop.ensuring(ZIO.succeed(replies.detached(id, session, pipe)))
  }
}

private[zio] object FrontEndSockets {
  private val Capacity = 1000

  /** FrontEnd へ送るコマンドを溜めて、1 つのファイバーで順に書きます。 */
  private final class Pipe extends Downstream.Pipe {
    private val frames = ArrayBlockingQueue[Option[ByteVector]](Capacity + 1)

    def offer(frame: ByteVector): Boolean =
      frames.size < Capacity && frames.offer(Some(frame))

    def complete(): Unit = {
      frames.offer(None)
      ()
    }

    // 送り終えたら、接続を閉じます
    def drain(socket: Socket): Task[Unit] =
      ZIO
        .attemptBlockingInterrupt(frames.take())
        .flatMap(
          _.fold(ZIO.attemptBlocking(socket.close()))(frame => {
            ZIO.attemptBlocking({
              socket.getOutputStream.write(frame.toArray)
              socket.getOutputStream.flush()
            }) *> drain(socket)
          })
        )
  }
}
