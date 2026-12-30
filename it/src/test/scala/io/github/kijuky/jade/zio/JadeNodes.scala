package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeEchoAgent
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.pekko.interop.JadeReadyAgent
import io.github.kijuky.jade.pekko.interop.agents.JadeTopicAgent
import io.github.kijuky.jade.pekko.security.TestCertificates
import zio.Duration
import zio.Schedule
import zio.Scope
import zio.ZIO

import java.nio.file.Files
import java.nio.file.Path
import java.util.concurrent.TimeoutException

/** ZIO のコンテナーと同じプラットフォームになる、別の JVM のオリジナルの JADE です。
  *
  * どれも、エージェントを起動し終えるまで待ちます。`Scope` を閉じると、障害と同じ強制終了をします。
  *
  * @param certificate コンテナー間を TLS にするときの、鍵と、信頼する証明書です
  */
private[zio] final class JadeNodes(certificate: Option[Path]) {

  /** 同じ証明書を使う、ZIO のコンテナーの設定です。 */
  val security: Security =
    Security(None, certificate.map(TestCertificates.context), true)

  /** `port` でコンテナーを受け付ける、バックアップを持てるメインコンテナーです。 */
  def main(port: Port): ZIO[Scope, Throwable, Unit] =
    start(
      port,
      port,
      Seq("-platform-id", "net", "-services", JadeNodes.Replication),
      Nil
    )

  /** `leader` のバックアップのメインコンテナーです。 */
  def backup(leader: Port): ZIO[Scope, Throwable, Unit] =
    start(
      leader,
      ContainerTools.freePort,
      Seq("-backupmain", "-services", JadeNodes.Replication),
      Nil
    )

  /** `leader` に参加する、jade-echo の居るコンテナーです。メインコンテナーが起動し直すと、参加し直します。 */
  def container(leader: Port): ZIO[Scope, Throwable, Unit] =
    start(
      leader,
      ContainerTools.freePort,
      Seq("-container", "-services", JadeNodes.Recovery),
      Seq(s"jade-echo:${classOf[JadeEchoAgent].getName}")
    )

  /** トピックを配るメインコンテナーです。 */
  def topics(port: Port): ZIO[Scope, Throwable, Unit] =
    start(
      port,
      port,
      Seq("-platform-id", "net", "-services", JadeNodes.Topics),
      Nil
    )

  /** `leader` に参加する、トピック `news.*` を受け取る listener の居るコンテナーです。メインコンテナーが起動し直すと、参加し直します。 */
  def listener(leader: Port): ZIO[Scope, Throwable, Unit] =
    start(
      leader,
      ContainerTools.freePort,
      Seq(
        "-container",
        "-services",
        s"${JadeNodes.Topics};${JadeNodes.Recovery}"
      ),
      Seq(s"listener:${classOf[JadeTopicAgent].getName}")
    )

  private def start(
      leader: Port,
      local: Port,
      options: Seq[String],
      agents: Seq[String]
  ): ZIO[Scope, Throwable, Unit] =
    for {
      ready <-
        ZIO.attemptBlocking(
          Files.createTempDirectory("ready").resolve("ready")
        )
      // 名前はプラットフォームの中で一意なので、コンテナーごとに変えます
      last = s"ready-$local:${classOf[JadeReadyAgent].getName}($ready)"
      addresses =
        Seq(
          "-host",
          "127.0.0.1",
          "-port",
          leader.toString,
          "-local-host",
          "127.0.0.1",
          "-local-port",
          local.toString
        )
      _ <-
        ZIO.acquireRelease(
          ZIO.attemptBlocking(
            JadeProcesses.boot(
              certificate.toSeq.flatMap(TestCertificates.jvmOptions),
              addresses ++ options ++ encryption ++
                Seq("-agents", (agents :+ last).mkString(";"))
            )
          )
        )(process => {
          ZIO.attemptBlocking(process.destroyForcibly().waitFor()).ignore
        })
      _ <-
        ZIO
          .attemptBlocking(Files.exists(ready))
          .repeat(
            Schedule.spaced(Duration.fromMillis(100)) *>
              Schedule.recurUntil[Boolean](identity)
          )
          .timeoutFail(TimeoutException("JADE does not start"))(
            Duration.fromSeconds(30)
          )
    } yield ()

  private def encryption: Seq[String] =
    if (certificate.isEmpty) Nil
    else Seq("-icps", "jade.imtp.leap.JICP.JICPSPeer")
}

private object JadeNodes {
  private val Topics = "jade.core.messaging.TopicManagementService"

  private val Replication =
    "jade.core.replication.MainReplicationService;" +
      s"jade.core.replication.AddressNotificationService;$Topics"

  private val Recovery = "jade.core.faultRecovery.FaultRecoveryService"
}
