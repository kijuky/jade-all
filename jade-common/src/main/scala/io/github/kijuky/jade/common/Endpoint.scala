package io.github.kijuky.jade.common

/** 接続先や待ち受けのホスト名です。 */
opaque type Host = String

object Host {
  def apply(name: String): Host =
    name

  /** 自分のマシンからだけ接続できます。 */
  val Loopback: Host = "127.0.0.1"

  extension (host: Host) {
    def value: String = host
  }
}

/** TCP のポート番号です。 */
opaque type Port = Int

object Port {
  def apply(number: Int): Port =
    number

  /** 待ち受けるときに指定すると、空いているポートを使います。 */
  val Any: Port = 0

  extension (port: Port) {
    def number: Int = port
  }
}

/** ホストとポートの組です。 */
final case class Endpoint(host: Host, port: Port)

object Endpoint {

  /** 自分のマシンの `port` です。 */
  def loopback(port: Port): Endpoint =
    Endpoint(Host.Loopback, port)
}
