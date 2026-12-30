package io.github.kijuky.jade.load

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress

import scala.concurrent.duration.*

/** 負荷テストの条件です。プロセスには、`名前=値` の引数で渡します。指定しなければ 0 です。
  *
  *   - `kind`: `zio`、`pekko`、`jade` のどれかです
  *   - `path`: 送る側と受ける側のつなぎ方です。`local` は同じコンテナー、`container` は参加したコンテナー、`http` は別のプラットフォーム、`mixed`
  *     は 3 つを混ぜます
  *   - `pairs`: 送る側と受ける側の組の数です
  *   - `count`、`window`、`size`: 1 組が送る数、応答を待たずに送る数、足す文字の数です
  *   - `seconds`: `count` でなく、この時間だけ続けます
  *   - `pace`: 応答が返ってから、次を送るまでのミリ秒です
  *   - `slow`: 1 組目の受ける側だけ、1 件ごとに待つミリ秒です
  *   - `ghosts`: 接続は受けるが応答しない相手に、続けて送る数です
  *   - `churn`、`joins`: 起動して 1 往復して止めるエージェントと、参加して外れるコンテナーの数です
  */
private[load] final case class LoadSettings(values: Map[String, String]) {

  def number(name: String): Int =
    values.get(name).fold(0)(_.toInt)

  def millis(name: String): FiniteDuration =
    number(name).millis

  val kind: String = values.getOrElse("kind", "zio")

  val role: LoadPlatform.Role =
    LoadPlatform.Role.valueOf(values.getOrElse("role", "Main"))

  def as(role: LoadPlatform.Role): LoadSettings =
    LoadSettings(values.updated("role", role.toString))

  def ports: LoadPlatform.Ports = {
    val containers = Port(number("containers"))
    role match {
      case LoadPlatform.Role.Main =>
        LoadPlatform.Ports(containers, Port(number("http")))
      case LoadPlatform.Role.Member =>
        LoadPlatform.Ports(containers, Port.Any)
      case LoadPlatform.Role.Far =>
        LoadPlatform.Ports(Port(number("others")), Port(number("far")))
    }
  }

  private val places: Seq[LoadPlatform.Role] =
    values.getOrElse("path", "local") match {
      case "container" => Seq(LoadPlatform.Role.Member)
      case "http"      => Seq(LoadPlatform.Role.Far)
      case "mixed"     => LoadPlatform.Role.values.toSeq
      case _           => Seq(LoadPlatform.Role.Main)
    }

  /** 別のプロセスで起動するコンテナーです。 */
  def others: Seq[LoadPlatform.Role] =
    places.filter(_ != LoadPlatform.Role.Main)

  /** `index` 組目の受ける側が居るコンテナーです。 */
  def placeOf(index: Int): LoadPlatform.Role =
    places(index % places.size)

  /** `index` 組目の受ける側の ID です。 */
  def sinkOf(index: Int): AgentId = {
    val role = placeOf(index)
    val addresses =
      if (role != LoadPlatform.Role.Far) Nil
      else
        Seq(TransportAddress(s"http://127.0.0.1:${number("far")}/acc"))
    AgentId(s"sink-$index@${role.platformName}", addresses)
  }

  def arguments: Seq[String] =
    values.map((name, value) => s"$name=$value").toSeq
}

private[load] object LoadSettings {

  def parse(arguments: Seq[String]): LoadSettings =
    LoadSettings(
      arguments
        .map(_.split("=", 2).toSeq)
        .collect({ case Seq(name, value) => name -> value })
        .toMap
    )
}
