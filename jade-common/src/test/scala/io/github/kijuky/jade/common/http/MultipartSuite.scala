package io.github.kijuky.jade.common.http

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.TransportAddress

import java.net.URI
import java.nio.charset.StandardCharsets
import java.time.Instant

class MultipartSuite extends munit.FunSuite {
  private val to =
    AgentId("echo@zio", Seq(TransportAddress("http://127.0.0.1:7778/acc")))

  private def text(bytes: Array[Byte]): String =
    String(bytes, StandardCharsets.UTF_8)

  test("作った本文を、Content-Type の区切りで読み戻せる") {
    val boundary = Multipart.newBoundary()
    val parts =
      Seq(
        "text/plain" -> "一つ目".getBytes(StandardCharsets.UTF_8),
        "text/plain" -> Array.emptyByteArray
      )
    val body = Multipart.encode(boundary, parts)
    val read =
      Multipart
        .boundaryOf(Multipart.contentType(boundary))
        .toRight("no boundary")
        .flatMap(Multipart.decode(_, body))
    assertEquals(read.map(_.map(text)), Right(Seq("一つ目", "")))
  }

  test("JADE の書く形の本文を読む") {
    val body =
      Seq(
        "This is not part of the MIME multipart encoded message.",
        "--a=b",
        "Content-Type: application/xml",
        "",
        "<envelope/>",
        "--a=b",
        "Content-Type: application/text",
        "",
        "(inform)",
        "--a=b--",
        ""
      ).mkString("\r\n").getBytes(StandardCharsets.US_ASCII)
    val boundary = Multipart.boundaryOf("multipart/mixed ; boundary=\"a=b\"")
    assertEquals(boundary, Some("a=b"))
    assertEquals(
      Multipart.decode("a=b", body).map(_.map(text)),
      Right(Seq("<envelope/>", "(inform)"))
    )
    assert(Multipart.decode("other", body).isLeft)
  }

  test("HTTP リクエストを作り、エンベロープの宛先とメッセージを読み戻せる") {
    val message = AclMessage(Performative.Request, Seq(to), "こんにちは")
    val request =
      RawHttp.request(URI(to.addresses.head), to, message, Instant.EPOCH)
    val end = "\r\n\r\n".getBytes(StandardCharsets.US_ASCII)
    val split = request.indexOfSlice(end) + end.length
    val head = request.take(split)
    val body = request.drop(split)
    val headers = text(head).split("\r\n").toSeq
    assertEquals(headers.head, "POST /acc HTTP/1.1")
    assert(headers.contains(s"Content-Length: ${body.length}"), headers)
    val kind =
      headers.collectFirst({
        case h if h.startsWith("Content-Type: ") =>
          h.drop("Content-Type: ".length)
      })
    assertEquals(
      HttpMessage
        .decode(kind, body)
        .map((read, receivers) => (read.content, receivers)),
      Right(("こんにちは", Seq(to)))
    )
  }

  test("状態行から状態の番号を読む") {
    assertEquals(RawHttp.status("HTTP/1.1 200 OK"), Some(200))
    assertEquals(RawHttp.status("HTTP/1.0 500"), Some(500))
    assertEquals(RawHttp.status("garbage"), None)
    assertEquals(RawHttp.port(URI("https://host/acc")), 443)
  }
}
