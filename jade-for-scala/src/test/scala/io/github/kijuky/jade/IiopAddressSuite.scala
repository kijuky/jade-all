package io.github.kijuky.jade

import jade.core.AID
import jade.core.ProfileImpl
import jade.domain.FIPAAgentManagement.Envelope
import jade.mtp.MTPException
import jade.mtp.TransportAddress
import jade.mtp.iiop.MessageTransportProtocol
import jade.util.ExtendedProperties

import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.nio.charset.StandardCharsets
import java.util.Date
import java.util.HexFormat
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit

/** IIOP の MTP が読むアドレスです。 */
class IiopAddressSuite extends munit.FunSuite {
  private val mtp = MessageTransportProtocol()

  // CORBA のポートは、符号の無い 16 ビットです。下位の 1 バイトが 128 以上のものも確かめます
  private val ports =
    Seq(0, 1, 127, 128, 255, 256, 1099, 1234, 32767, 32768, 50000, 65535)

  // 長さの下位の 2 バイトが、それぞれ 128 以上になるものも確かめます
  private val keys =
    Seq(1, 103, 104, 128, 255, 256, 384, 40000).map("k" * _)

  private def corbaloc(port: String): String = s"corbaloc::127.0.0.1:$port/key"

  /** ポートが `port`、オブジェクトキーが `key` で、数を `order` の順で書いた IOR です。 */
  private def ior(port: Int, key: String, order: ByteOrder): String = {
    def text(buffer: ByteBuffer, value: String): ByteBuffer =
      buffer
        .putInt(value.length + 1)
        .put(value.getBytes(StandardCharsets.US_ASCII))
        .put(0: Byte)
    val flag: Byte = if (order == ByteOrder.LITTLE_ENDIAN) 1 else 0
    // IIOP 1.0 のプロファイルです。ポートと鍵の位置は、詰め物が無くてもそろいます
    val profile = ByteBuffer.allocate(24 + key.length).order(order)
    profile.put(flag).put(1: Byte).put(0: Byte).put(0: Byte)
    text(profile, "127.0.0.1").putShort(port.toShort)
    profile
      .putInt(key.length)
      .put(key.getBytes(StandardCharsets.US_ASCII))
    val whole = ByteBuffer.allocate(40 + profile.capacity).order(order)
    text(whole.put(flag).position(4), "IDL:FIPA/MTS:1.0").position(28)
    whole.putInt(1).putInt(0).putInt(profile.capacity).put(profile.array)
    s"IOR:${HexFormat.of.formatHex(whole.array)}"
  }

  private def portOf(address: String): String =
    mtp.strToAddr(address).getPort

  test("corbaloc のポートを、65535 まで読む") {
    assertEquals(
      ports.map(port => portOf(corbaloc(port.toString))),
      ports.map(_.toString)
    )
  }

  test("corbaloc から組み立てた IOR を読んでも、同じポートになる") {
    assertEquals(
      ports.map(port => {
        portOf(mtp.addrToStr(mtp.strToAddr(corbaloc(port.toString))))
      }),
      ports.map(_.toString)
    )
  }

  test("ほかの ORB が書いた IOR のポートを、どちらのバイト順でも読む") {
    Seq(ByteOrder.BIG_ENDIAN, ByteOrder.LITTLE_ENDIAN).foreach(order => {
      assertEquals(
        ports.map(port => portOf(ior(port, "key", order))),
        ports.map(_.toString),
        order.toString
      )
    })
  }

  test("長いオブジェクトキーの corbaloc から組み立てた IOR を読んでも、同じキーになる") {
    keys.foreach(key => {
      val written =
        mtp.addrToStr(mtp.strToAddr(s"corbaloc::127.0.0.1:1099/$key"))
      assert(mtp.strToAddr(written).getFile == key, key.length)
    })
  }

  test("長いホスト名の corbaloc から組み立てた IOR を読んでも、同じホスト名になる") {
    val host = Seq.fill(4)("h" * 50).mkString(".")
    val written = mtp.addrToStr(mtp.strToAddr(s"corbaloc::$host:1099/key"))
    assertEquals(mtp.strToAddr(written).getHost, host)
  }

  test("ほかの ORB が書いた IOR の長いオブジェクトキーを、どちらのバイト順でも読む") {
    for {
      order <- Seq(ByteOrder.BIG_ENDIAN, ByteOrder.LITTLE_ENDIAN)
      key <- keys
    } {
      val address = mtp.strToAddr(ior(1099, key, order))
      assert(address.getFile == key, s"$order ${key.length}")
    }
  }

  test("ポートとして使えない値は、アドレスの誤りとして拒否する") {
    Seq("-1", "65536", "port", "").foreach(port => {
      intercept[MTPException](mtp.strToAddr(corbaloc(port)))
    })
  }

  test("待ち受けているポートを corbaloc で書いても、メッセージが届く") {
    val got = LinkedBlockingQueue[String]()
    val receiver = MessageTransportProtocol()
    val address: TransportAddress =
      receiver.activate(
        (_, payload) => got.put(String(payload, StandardCharsets.US_ASCII)),
        ProfileImpl(ExtendedProperties())
      )
    try {
      val payload = "hello".getBytes(StandardCharsets.US_ASCII)
      val envelope = Envelope()
      envelope.setFrom(AID("asker@a", AID.ISGUID))
      envelope.addTo(AID("answerer@b", AID.ISGUID))
      envelope.setDate(Date(0))
      envelope.setAclRepresentation("fipa.acl.rep.string.std")
      envelope.setPayloadLength(payload.length.toLong)
      // OS が割り当てるので、Linux では 32768 以上のポートになります
      val port = address.getPort
      mtp.deliver(
        s"corbaloc::${address.getHost}:$port/${address.getFile}",
        envelope,
        payload
      )
      assertEquals(got.poll(10, TimeUnit.SECONDS), "hello", port)
    } finally receiver.deactivate()
  }
}
