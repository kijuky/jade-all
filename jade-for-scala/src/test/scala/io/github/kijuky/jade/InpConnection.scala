package io.github.kijuky.jade

import jade.imtp.leap.JICP.JICPPacket
import jade.imtp.leap.JICP.JICPProtocol
import jade.imtp.leap.nio.NIOJICPConnection

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicBoolean

/** 分割コンテナーの FrontEnd が、BackEnd からのコマンドを受け取る接続です。通信はせず、メモリーの中で受け渡します。
  * NIOBEDispatcher が求めるので、NIOJICPConnection を継承します。
  */
class InpConnection extends NIOJICPConnection {
  private val commands = LinkedBlockingQueue[JICPPacket]()
  // 閉じると None が入ります
  private val responses = LinkedBlockingQueue[Option[JICPPacket]]()
  private val closed = AtomicBoolean(false)

  override def writePacket(packet: JICPPacket): Int = {
    if (closed.get()) throw IOException("closed")
    commands.put(packet)
    packet.getLength
  }

  override def readPacket(): JICPPacket =
    responses.take().getOrElse(throw IOException("closed"))

  override def close(): Unit = {
    closed.set(true)
    responses.put(None)
  }

  override def getRemoteHost(): String = "test"

  /** 次に届いたコマンドの、番号とメッセージの内容です。 */
  def received(): Option[(Int, String)] =
    Option(commands.poll(10, TimeUnit.SECONDS)).map(packet => {
      val data = String(packet.getData, StandardCharsets.ISO_8859_1)
      val content = "message-[0-9]+".r.findFirstIn(data).getOrElse(data)
      (packet.getSessionID.toInt, content)
    })

  /** 正しく処理したと返事をします。 */
  def answer(sessionId: Int): Unit = {
    // コマンドの種類 (OK) と、引数の数です
    val response =
      JICPPacket(
        JICPProtocol.RESPONSE_TYPE,
        JICPProtocol.DEFAULT_INFO,
        Array[Byte](1, 0)
      )
    response.setSessionID(sessionId.toByte)
    responses.put(Some(response))
  }
}
