package io.github.kijuky.jade.pekko.security

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeEchoAgent
import io.github.kijuky.jade.pekko.interop.JadeOutput
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.pekko.security.TestCertificates

import java.nio.file.Path
import scala.util.Using

/** オリジナルの JADE の HTTPS の MTP と、HTTPS でメッセージを往復させます。 */
class TlsSuite extends JadeOutput {

  private def start(name: String, security: Security): PekkoPlatform =
    ContainerTools.await(
      PekkoPlatform.start(
        PlatformName(name),
        Endpoint.loopback(Port.Any),
        100,
        security
      )
    )

  private def secure(file: Path): PekkoPlatform =
    start("secure", Security(Some(TestCertificates.context(file)), None, true))

  private def freeAddress(scheme: String): String =
    s"$scheme://127.0.0.1:${ContainerTools.freePort}/acc"

  /** `addresses` で待ち受けて、証明書 `file` を使う JADE のプラットフォーム `tls` です。 */
  private def bootJade(file: Path, addresses: String*): AutoCloseable = {
    val port = ContainerTools.freePort.toString
    val mtps =
      addresses.map(address => {
        s"jade.mtp.http.MessageTransportProtocol($address)"
      })
    JadeProcesses.jadeResource(
      JadeProcesses.boot(
        Seq(
          "-host",
          "127.0.0.1",
          "-port",
          port,
          "-local-host",
          "127.0.0.1",
          "-local-port",
          port,
          "-platform-id",
          "tls",
          "-mtp",
          mtps.mkString(";"),
          "-jade_mtp_http_https_keyStoreType",
          "JKS",
          "-jade_mtp_http_https_keyStoreFile",
          file.toString,
          // 接続してくる相手にも、証明書を求めます
          "-jade_mtp_http_https_needClientAuth",
          "yes",
          "-jade_mtp_http_https_trustManagerClass",
          "jade.mtp.http.https.FriendListAuthentication",
          "-jade_mtp_http_https_friendListFile",
          file.toString,
          "-jade_mtp_http_https_friendListFilePass",
          TestCertificates.password,
          "-jade_mtp_http_https_keyStorePass",
          TestCertificates.password,
          "-agents",
          s"answerer:${classOf[JadeEchoAgent].getName}"
        )
      )
    )
  }

  private def ask(pekko: PekkoPlatform, address: String): String =
    TlsTools.ask(
      pekko,
      AgentId("answerer@tls", Seq(TransportAddress(address))),
      30
    )

  test("HTTPS で、JADE のエージェントに尋ねて答えを受け取る") {
    val file = TestCertificates.keyStore
    Using.resource(secure(file))(pekko => {
      assert(pekko.address.startsWith("https://"), pekko.address)
      val address = freeAddress("https")
      Using.resource(bootJade(file, address))(_ => {
        assertEquals(ask(pekko, address), "jade:hello")
      })
    })
  }

  test("HTTPS と HTTP の両方で待ち受ける JADE に、どちらでも尋ねて答えを受け取る") {
    val file = TestCertificates.keyStore
    Using.resource(secure(file))(pekko => {
      Using.resource(start("plain", Security.none))(plain => {
        val (https, http) = (freeAddress("https"), freeAddress("http"))
        Using.resource(bootJade(file, https, http))(_ => {
          assertEquals(ask(pekko, https), "jade:hello")
          assertEquals(ask(plain, http), "jade:hello")
        })
      })
    })
  }
}
