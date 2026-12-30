package io.github.kijuky.jade.common.http

import scodec.bits.ByteVector

import java.nio.charset.StandardCharsets
import java.util.UUID
import scala.annotation.tailrec

/** HTTP の MTP が使う `multipart/mixed` の本文（RFC 2046）を、実行環境によらず読み書きします。 */
private[jade] object Multipart {
  private val Crlf = ByteVector(13, 10)
  private val HeaderEnd = Crlf ++ Crlf

  /** 区切りの文字列を作ります。JADE は boundary が引用符で囲まれている前提で読むので、引用符が必須になる "=" を含めます。 */
  def newBoundary(): String =
    s"=_${UUID.randomUUID().toString.replace("-", "")}"

  /** `Content-Type` の値です。 */
  def contentType(boundary: String): String =
    s"""multipart/mixed; boundary="$boundary""""

  /** `Content-Type` の値から、区切りの文字列を取り出します。 */
  def boundaryOf(contentType: String): Option[String] =
    contentType
      .split(';')
      .map(_.trim)
      .collectFirst({
        case parameter if parameter.toLowerCase.startsWith("boundary=") =>
          parameter.drop("boundary=".length).stripPrefix("\"").stripSuffix("\"")
      })
      .filter(_.nonEmpty)

  /** 部分の `Content-Type` と中身から、本文を作ります。 */
  def encode(
      boundary: String,
      parts: Seq[(String, Array[Byte])]
  ): Array[Byte] = {
    val bodies =
      parts.map((kind, content) => {
        ascii(s"--$boundary\r\nContent-Type: $kind\r\n\r\n") ++
          ByteVector(content) ++ Crlf
      })
    (bodies.foldLeft(ByteVector.empty)(_ ++ _) ++ ascii(
      s"--$boundary--\r\n"
    )).toArray
  }

  /** 本文を部分に分け、それぞれの中身を返します。部分の見出しは読み飛ばします。 */
  def decode(
      boundary: String,
      body: Array[Byte]
  ): Either[String, Seq[Array[Byte]]] = {
    val delimiter = ascii(s"--$boundary")
    val bytes = ByteVector(body)
    val first = bytes.indexOfSlice(delimiter)
    Either.cond(
      first >= 0,
      parts(
        bytes.drop(first + delimiter.size),
        Crlf ++ delimiter,
        Vector.empty
      ),
      "no multipart boundary in the body"
    )
  }

  // `rest` は区切りの直後からです。"--" が続けば終わりです
  @tailrec
  private def parts(
      rest: ByteVector,
      delimiter: ByteVector,
      found: Vector[Array[Byte]]
  ): Seq[Array[Byte]] = {
    val next = rest.indexOfSlice(delimiter)
    if (rest.startsWith(ascii("--")) || next < 0) found
    else {
      val part = rest.take(next)
      val start = part.indexOfSlice(HeaderEnd)
      val content = if (start < 0) part else part.drop(start + HeaderEnd.size)
      parts(
        rest.drop(next + delimiter.size),
        delimiter,
        found :+ content.toArray
      )
    }
  }

  private def ascii(text: String): ByteVector =
    ByteVector(text.getBytes(StandardCharsets.US_ASCII))
}
