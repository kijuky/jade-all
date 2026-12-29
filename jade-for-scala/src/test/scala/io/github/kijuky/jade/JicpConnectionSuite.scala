package io.github.kijuky.jade

import jade.imtp.leap.JICP.JICPConnection
import jade.imtp.leap.JICP.JICPPacket
import jade.imtp.leap.JICP.JICPProtocol

import java.io.ByteArrayOutputStream
import java.io.OutputStream
import java.net.Socket
import java.nio.charset.StandardCharsets
import java.util.concurrent.CyclicBarrier
import scala.concurrent.Await
import scala.concurrent.ExecutionContext.Implicits.*
import scala.concurrent.Future
import scala.concurrent.blocking
import scala.concurrent.duration.*

/** 1 つの JICP の接続に、複数のスレッドから書いたときのパケットです。 */
class JicpConnectionSuite extends munit.FunSuite {

  /** 通信はせず、書いたものを溜めます。 */
  private class RecordingSocket extends Socket {
    private val written = ByteArrayOutputStream()
    override def getOutputStream: OutputStream = written
    def content: Seq[Byte] = written.toByteArray.toSeq
  }

  private def packet(content: String): JICPPacket =
    JICPPacket(
      JICPProtocol.COMMAND_TYPE,
      JICPProtocol.DEFAULT_INFO,
      content.getBytes(StandardCharsets.US_ASCII)
    )

  private def bytes(packet: JICPPacket): Seq[Byte] = {
    val out = ByteArrayOutputStream()
    packet.writeTo(out)
    out.toByteArray.toSeq
  }

  test("2 つのスレッドが同時に書いても、どちらのパケットも 1 度ずつ、そのまま届く") {
    val response = packet("response")
    val command = packet("a longer command")
    val expected =
      Set(bytes(response) ++ bytes(command), bytes(command) ++ bytes(response))
    val together = CyclicBarrier(2)

    val broken =
      (1 to 2000).count(_ => {
        val socket = RecordingSocket()
        val connection = JICPConnection(socket)
        val writing =
          Future.traverse(Seq(response, command))(packet => {
            Future(blocking {
              together.await()
              connection.writePacket(packet)
            })
          })
        Await.result(writing, 10.seconds)
        !expected.contains(socket.content)
      })
    assertEquals(broken, 0)
  }
}
