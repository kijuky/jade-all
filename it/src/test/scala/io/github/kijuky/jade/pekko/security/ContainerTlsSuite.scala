package io.github.kijuky.jade.pekko.security

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeEchoAgent
import io.github.kijuky.jade.pekko.interop.JadeOutput
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.pekko.security.TestCertificates
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.nio.file.Path
import scala.concurrent.Promise
import scala.util.Using

/** オリジナルの JADE のコンテナーと、コンテナー間を TLS にしてつなぎます。 */
class ContainerTlsSuite extends JadeOutput {

  private def secureJade(
      file: Path,
      listening: Port,
      options: Seq[String]
  ): Process = {
    val common =
      Seq(
        "-host",
        "127.0.0.1",
        "-local-host",
        "127.0.0.1",
        "-local-port",
        listening.toString,
        "-icps",
        "jade.imtp.leap.JICP.JICPSPeer"
      )
    JadeProcesses.boot(TestCertificates.jvmOptions(file), common ++ options)
  }

  test("コンテナー間を TLS にして、証明書のある JADE のコンテナーが参加する") {
    val file = TestCertificates.keyStore
    val security = Security(None, Some(TestCertificates.context(file)), true)
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(
          PlatformName("locked"),
          Endpoint.loopback(Port.Any),
          Port.Any,
          100,
          security
        )
      )
    )(main => {
      val got = Promise[String]()
      ContainerTools.await(
        main.spawn(
          LocalName("judge"),
          PekkoAgent(_ => {
            Behaviors.receiveMessage[AclMessage](message => {
              got.success(message.content)
              Behaviors.stopped
            })
          })
        )
      )
      val port = ContainerTools.joinPort(main)
      // 平文のコンテナーは、参加できません
      intercept[Exception](
        ContainerTools.await(PekkoPlatform.join(Endpoint.loopback(port)))
      )
      // 信頼されていない証明書では、参加できません
      val stranger =
        Security(
          None,
          Some(TestCertificates.context(TestCertificates.keyStore)),
          false
        )
      intercept[Exception](
        ContainerTools.await(
          PekkoPlatform.join(
            Endpoint.loopback(port),
            Endpoint.loopback(Port.Any),
            Port.Any,
            stranger
          )
        )
      )

      val agent = s"listener:${classOf[JadeEchoAgent].getName}"
      val jade =
        secureJade(
          file,
          ContainerTools.freePort,
          Seq("-container", "-port", port.toString, "-agents", agent)
        )
      Using.resource(JadeProcesses.jadeResource(jade))(_ => {
        Using.resource(
          ContainerTools.await(
            PekkoPlatform
              .join(
                Endpoint.loopback(port),
                Endpoint.loopback(Port.Any),
                Port.Any,
                security
              )
          )
        )(member => {
          val to = member.agentId(LocalName("listener"))
          assertEquals(TlsTools.ask(member, to, 30), "jade:hello")
        })
      })
    })
  }

  test("TLS の JADE のメインコンテナーに参加する") {
    val file = TestCertificates.keyStore
    val security = Security(None, Some(TestCertificates.context(file)), true)
    val port = ContainerTools.freePort
    val agent = s"listener:${classOf[JadeEchoAgent].getName}"
    val options =
      Seq("-port", port.toString, "-platform-id", "locked", "-agents", agent)
    // メインコンテナーは、local-port で参加を受けます
    val main = secureJade(file, port, options)
    Using.resource(JadeProcesses.jadeResource(main))(_ => {
      val probe = PekkoAgent(_ => Behaviors.empty[AclMessage])
      Using.resource(
        ContainerTools.joinWhenReady(port, security, "probe", probe)
      )(member => {
        val to = member.agentId(LocalName("listener"))
        assertEquals(TlsTools.ask(member, to, 30), "jade:hello")
      })
    })
  }
}
