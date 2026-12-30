package io.github.kijuky.jade.zio.jicp

import io.github.kijuky.jade.common.jicp.codec.JicpPacket
import scodec.bits.BitVector
import scodec.bits.ByteVector
import zio.Ref
import zio.Task
import zio.UIO
import zio.ZIO

import java.net.Socket

/** 1 本の接続から、JICP の枠を 1 つずつ読みます。 */
private[zio] final class PacketReader private (
    socket: Socket,
    state: Ref[(BitVector, Vector[JicpPacket])]
) {
  private val ChunkBytes = 64 * 1024

  /** 次の枠です。相手が切っていれば `None` です。 */
  def next: Task[Option[JicpPacket]] =
    state
      .modify((rest, ready) => {
        ready match {
          case first +: others => (Some(first), (rest, others))
          case _               => (None, (rest, ready))
        }
      })
      .flatMap(
        _.fold(
          read.flatMap(_.fold(ZIO.none)(chunk => {
            state.update((rest, _) => JicpPacket.feed(rest, chunk)) *> next
          }))
        )(ZIO.some)
      )

  /** 枠を書きます。 */
  def write(packet: JicpPacket): Task[Unit] =
    ZIO.attemptBlocking({
      socket.getOutputStream.write(packet.encode.toArray)
      socket.getOutputStream.flush()
    })

  private def read: Task[Option[ByteVector]] =
    ZIO.attemptBlockingCancelable({
      val buffer = Array.ofDim[Byte](ChunkBytes)
      val count = socket.getInputStream.read(buffer)
      Option.when(count >= 0)(ByteVector(buffer, 0, count))
    })(ZIO.succeed(socket.close()))
}

private[zio] object PacketReader {

  def make(socket: Socket): UIO[PacketReader] =
    Ref
      .make((BitVector.empty, Vector.empty[JicpPacket]))
      .map(state => PacketReader(socket, state))
}
