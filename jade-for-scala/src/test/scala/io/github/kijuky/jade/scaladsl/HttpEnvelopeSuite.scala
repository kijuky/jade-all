package io.github.kijuky.jade.scaladsl

import jade.core.AID
import jade.domain.FIPAAgentManagement.Envelope
import jade.domain.FIPAAgentManagement.Property
import jade.domain.FIPAAgentManagement.ReceivedObject
import jade.mtp.http.HTTPIO
import jade.mtp.http.XMLCodec

import java.io.ByteArrayInputStream
import java.io.ByteArrayOutputStream
import java.io.StringReader
import java.nio.charset.Charset
import java.nio.charset.StandardCharsets
import java.util.Date
import javax.xml.parsers.SAXParserFactory

/** HTTP の MTP が書くエンベロープと、読むエンベロープです。 */
class HttpEnvelopeSuite extends munit.FunSuite {
  // 𠮷 は、UTF-16 では 2 つの文字で表します
  private val names = Seq("受付@jade", "𠮷野家@jade", "café@jade", "echo@jade")
  private val boundary = "a-boundary".getBytes(StandardCharsets.US_ASCII)

  /** JDK のデフォルトのパーサーでエンベロープを読みます。 */
  private def parse(xml: String): Envelope = {
    // HTTPServer は、指定が無ければデフォルトのパーサーのクラス名を XMLCodec に渡します
    val reader = SAXParserFactory.newInstance().newSAXParser().getXMLReader
    XMLCodec(reader.getClass.getName).parse(StringReader(xml))
  }

  /** `from` から送るエンベロープです。 */
  private def envelope(from: String): Envelope = {
    val created = Envelope()
    created.setFrom(AID(from, AID.ISGUID))
    created.setDate(Date(0))
    created
  }

  /** エンベロープ `envelope` で送るリクエストの、本文です。 */
  private def body(envelope: Envelope): Array[Byte] =
    HTTPIO.createHTTPBody(envelope, boundary, Array[Byte]('x'))

  private def body(from: String): Array[Byte] = body(envelope(from))

  /** リクエストを受け取って、エンベロープを読みます。 */
  private def read(body: Array[Byte]): Envelope = {
    val header =
      "POST /acc HTTP/1.1\r\n" +
        "Content-Type: multipart/mixed; boundary=\"a-boundary\"\r\n\r\n"
    val xml = StringBuffer()
    HTTPIO.readAll(
      ByteArrayInputStream(header.getBytes(StandardCharsets.US_ASCII) ++ body),
      xml,
      ByteArrayOutputStream(),
      StringBuffer()
    )
    parse(xml.toString)
  }

  /** リクエストを受け取って、エンベロープの送信者の名前を読みます。 */
  private def received(body: Array[Byte]): String =
    read(body).getFrom.getName

  /** 名前を文字参照にせず、`charset` でそのまま書いた本文です。 */
  private def raw(from: String, charset: Charset): Array[Byte] =
    String(body("NAME"), StandardCharsets.US_ASCII)
      .replace("NAME", from)
      .getBytes(charset)

  test("JDK のデフォルトのパーサーでエンベロープを読む") {
    val envelope =
      parse(
        """<?xml version="1.0"?><envelope><params index="1">""" +
          """<payload-encoding>UTF-8</payload-encoding></params></envelope>"""
      )

    assertEquals(envelope.getPayloadEncoding, StandardCharsets.UTF_8.name)
  }

  test("エンベロープに書いた名前を、そのまま読む") {
    assertEquals(names.map(name => received(body(name))), names)
  }

  test("ASCII の文字だけでエンベロープを書くので、1 バイトを 1 文字と読む相手にも名前が伝わる") {
    names.foreach(name => {
      val written = body(name)
      assert(written.forall(_ >= 0), name)
      val text = String(written, StandardCharsets.ISO_8859_1)
      val start = text.indexOf("<?xml")
      val end = text.indexOf("</envelope>") + "</envelope>".length
      val xml = text.substring(start, end)
      assertEquals(parse(xml).getFrom.getName, name)
    })
  }

  test("UTF-8 で書かれたエンベロープを読む") {
    assertEquals(
      names.map(name => received(raw(name, StandardCharsets.UTF_8))),
      names
    )
  }

  test("前のバージョンの JADE が 1 文字を 1 バイトで書いたエンベロープも、読める") {
    assertEquals(
      received(raw("café@jade", StandardCharsets.ISO_8859_1)),
      "café@jade"
    )
  }

  test("XML で特別な意味を持つ文字を、どの項目でもそのまま伝える") {
    val text = "a&b <c> \"d\" 'e' &amp; ]]>"
    val url = "http://127.0.0.1:7778/acc?a=1&b=2"
    val sent = envelope("R&D<1>@jade")
    sent.getFrom.addAddresses(url)
    sent.setComments(text)
    sent.addProperties(Property(text, text))
    val stamp = ReceivedObject()
    stamp.setDate(Date(0))
    stamp.setBy(url)
    stamp.setFrom(text)
    sent.setReceived(stamp)

    val got = read(body(sent))

    assertEquals(got.getFrom.getName, "R&D<1>@jade")
    assertEquals(got.getFrom.getAddressesArray.toSeq, Seq(url))
    assertEquals(got.getComments, text)
    val property = got.getAllProperties.next().asInstanceOf[Property]
    assertEquals((property.getName, property.getValue), (text, text: AnyRef))
    assertEquals((got.getReceived.getBy, got.getReceived.getFrom), (url, text))
  }

  test("改行とタブを、中身でも属性でもそのまま伝える") {
    val text = "1\r\n2\n3\t4"
    val sent = envelope("echo@jade")
    sent.setComments(text)
    sent.addProperties(Property(text, text))

    val got = read(body(sent))

    assertEquals(got.getComments, text)
    val property = got.getAllProperties.next().asInstanceOf[Property]
    assertEquals((property.getName, property.getValue), (text, text: AnyRef))
  }

  test("XML で書けない文字は ? にして、エンベロープを読めるようにする") {
    val sent = envelope("echo@jade")
    sent.setComments("a\u0000b\u001bc\ud842d\uffffe")

    assertEquals(read(body(sent)).getComments, "a?b?c?d?e")
  }
}
