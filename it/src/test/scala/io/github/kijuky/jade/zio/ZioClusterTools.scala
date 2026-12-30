package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeOutput
import zio.Duration
import zio.Exit
import zio.Schedule
import zio.Scope
import zio.UIO
import zio.ZEnvironment
import zio.ZIO

import java.util.concurrent.TimeoutException
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*

/** メインコンテナーを止めるテストで使うユーティリティです。 */
private[zio] trait ZioClusterTools extends JadeOutput {
  override val munitTimeout: FiniteDuration = 150.seconds

  protected val any: Endpoint = Endpoint.loopback(Port.Any)

  /** メインコンテナーのポートを受け取って起動する、メインコンテナーかバックアップです。 */
  protected type Node = Port => ZIO[Scope, Throwable, Any]

  private val askers = AtomicInteger()

  /** `start` で起動したものと、それだけを先に止める処理です。 */
  protected def stoppable[A](
      start: ZIO[Scope, Throwable, A]
  ): ZIO[Scope, Throwable, (A, UIO[Unit])] =
    for {
      own <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
      started <- start.provideEnvironment(ZEnvironment(own))
    } yield (started, own.close(Exit.unit))

  /** `platform` に新しいエージェントを起動し、`to` に尋ねて、`answer` が返るまで繰り返します。
    *
    * エージェントの起動はメインコンテナーに登録するので、メインコンテナーが止まっている間は失敗します。
    */
  protected def greet(
      platform: ZioPlatform,
      to: String,
      answer: String
  ): ZIO[Any, Throwable, Unit] =
    ZIO
      .succeed(s"asker-${askers.incrementAndGet()}")
      .flatMap(ZioTesting.asks(platform, _, AgentId(s"$to@${platform.name}")))
      .filterOrFail(_.contains(answer))(TimeoutException(s"no $answer"))
      .timeoutFail(TimeoutException(s"no $answer"))(Duration.fromSeconds(5))
      .retry(Schedule.spaced(Duration.fromSeconds(1)) && Schedule.recurs(40))
      .unit

  /** `jade` と同じ証明書を使う、ZIO のメインコンテナーです。 */
  protected def zioMain(jade: JadeNodes): Node =
    port => {
      ZioPlatform
        .main(PlatformName("net"), Endpoint.loopback(port), any, jade.security)
    }

  /** `jade` と同じ証明書を使う、ZIO のバックアップのメインコンテナーです。 */
  protected def zioStandby(jade: JadeNodes): Node =
    port => {
      ZioPlatform.standby(Endpoint.loopback(port), any, any, jade.security)
    }

  /** `main` に JADE と ZIO のコンテナーを参加させ、`backups` を順に起動します。
    *
    * それから、メインと、最後の 1 つを除くバックアップを順に止めます。止めるたびに、2 つのコンテナーが新しいメインを通して話せることを確かめます。
    */
  protected def takesOver(jade: JadeNodes)(main: Node, backups: Node*): Unit = {
    val port = ContainerTools.freePort
    ZioTesting.run(Duration.fromSeconds(140))(for {
      stopMain <- stoppable(main(port)).map((_, stop) => stop)
      _ <- jade.container(port)
      member <-
        ZioPlatform.join(Endpoint.loopback(port), any, any, jade.security)
      _ <- greet(member, "jade-echo", "jade:hello")
      stops <-
        ZIO.foreach(backups)(backup => {
          stoppable(backup(port)).map((_, stop) => stop)
        })
      _ <-
        ZIO.foreachDiscard(stopMain +: stops.dropRight(1))(stop => {
          stop *> greet(member, "jade-echo", "jade:hello")
        })
    } yield ())
  }
}
