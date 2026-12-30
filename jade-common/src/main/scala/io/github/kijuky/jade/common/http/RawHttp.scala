package io.github.kijuky.jade.common.http

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId

import java.net.URI
import java.nio.charset.StandardCharsets
import java.time.Instant

/** HTTP の MTP のリクエストを、ソケットに直接書く実行環境のための、リクエストのバイト列と応答の読み方です。
  *
  * JADE の応答は長さが無く、接続も閉じないので、状態行だけを読んで接続を閉じます。
  */
private[jade] object RawHttp {

  /** `url` に `to` 宛ての `message` を送る、POST リクエストです。送ったら接続を閉じるように頼みます。 */
  def request(
      url: URI,
      to: AgentId,
      message: AclMessage,
      date: Instant
  ): Array[Byte] = {
    val boundary = Multipart.newBoundary()
    val body =
      Multipart.encode(boundary, HttpMessage.encode(to, message, date))
    val path = Option(url.getRawPath).filter(_.nonEmpty).getOrElse("/")
    val head =
      Seq(
        s"POST $path HTTP/1.1",
        s"Host: ${url.getHost}:${port(url)}",
        s"Content-Type: ${Multipart.contentType(boundary)}",
        s"Content-Length: ${body.length}",
        "Cache-Control: no-cache",
        "Connection: close",
        "",
        ""
      ).mkString("\r\n")
    head.getBytes(StandardCharsets.US_ASCII) ++ body
  }

  /** 指定が無ければ、スキームのデフォルトのポートです。 */
  def port(url: URI): Int =
    if (url.getPort >= 0) url.getPort
    else if (url.getScheme == "https") 443
    else 80

  /** 状態行（`HTTP/1.1 200 OK`）から、状態の番号を読みます。 */
  def status(line: String): Option[Int] =
    line.trim.split(' ') match {
      case Array(version, code, _*) if version.startsWith("HTTP/") =>
        code.toIntOption
      case _ => None
    }
}
