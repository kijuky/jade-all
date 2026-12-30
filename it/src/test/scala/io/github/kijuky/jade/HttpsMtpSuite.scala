package io.github.kijuky.jade

import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.security.TestCertificates
import jade.core.AID
import jade.core.Profile
import jade.core.ProfileImpl
import jade.domain.FIPAAgentManagement.Envelope
import jade.mtp.http.HTTPAddress
import jade.mtp.http.HTTPSocketFactory
import jade.mtp.http.MessageTransportProtocol
import jade.mtp.http.https.FriendListAuthentication
import jade.mtp.http.https.NoAuthentication
import jade.util.ExtendedProperties

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.Path
import java.security.SecureRandom
import java.util.Date
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import javax.net.ssl.SSLContext
import javax.net.ssl.SSLServerSocket
import javax.net.ssl.SSLSocket
import scala.util.Using

/** 同じ JVM で、JADE の HTTPS の MTP と HTTP の MTP を開きます。 */
class HttpsMtpSuite extends munit.FunSuite {

  /** 待ち受けている MTP です。 */
  private class Listening(scheme: String, profile: Profile)
      extends AutoCloseable {
    private val got = LinkedBlockingQueue[String]()
    private val mtp = MessageTransportProtocol()
    val port: Int = ContainerTools.freePort.number
    private val address = s"$scheme://127.0.0.1:$port/acc"
    mtp.activate(
      (_, payload) => got.put(String(payload, StandardCharsets.US_ASCII)),
      mtp.strToAddr(address),
      profile
    )

    /** `to` に送って、届いたものを受け取ります。 */
    def send(to: Listening, content: String): String = {
      val envelope = Envelope()
      envelope.setFrom(AID("asker@a", AID.ISGUID))
      envelope.setDate(Date(0))
      mtp.deliver(
        to.address,
        envelope,
        content.getBytes(StandardCharsets.US_ASCII)
      )
      to.got.poll(10, TimeUnit.SECONDS)
    }

    override def close(): Unit = mtp.deactivate(mtp.strToAddr(address))
  }

  private def profile(parameters: (String, String)*): Profile = {
    val created = ProfileImpl(ExtendedProperties())
    parameters.foreach(created.setParameter(_, _))
    created
  }

  private def http: Listening = Listening("http", profile())

  /** 証明書が `keyStore` にあるプロファイルです。 */
  private def secured(keyStore: Path, more: (String, String)*): Profile = {
    val parameters =
      Seq(
        "jade_mtp_http_https_keyStoreFile" -> keyStore.toString,
        "jade_mtp_http_https_keyStorePass" -> TestCertificates.password
      )
    profile((parameters ++ more)*)
  }

  private def https(keyStore: Path, more: (String, String)*): Listening =
    Listening("https", secured(keyStore, more*))

  /** `friend` の証明書を持つ相手だけと話します。 */
  private def strict(keyStore: Path, friend: Path): Listening =
    https(
      keyStore,
      "jade_mtp_http_https_needClientAuth" -> "yes",
      "jade_mtp_http_https_trustManagerClass" ->
        classOf[FriendListAuthentication].getName,
      "jade_mtp_http_https_friendListFile" -> friend.toString,
      "jade_mtp_http_https_friendListFilePass" -> TestCertificates.password
    )

  // どの証明書も信用し、こちらの証明書は見せません
  private val anonymous: SSLContext = {
    val context = SSLContext.getInstance("TLS")
    context.init(Array.empty, Array(NoAuthentication()), SecureRandom())
    context
  }

  /** `to` につなぎます。 */
  private def handshake(to: Listening): Unit =
    Using.resource(
      anonymous.getSocketFactory.createSocket("127.0.0.1", to.port)
    )({
      case tls: SSLSocket =>
        // TLS 1.3 では、こちらの証明書が無くて拒否されても、読むまで分かりません
        tls.setEnabledProtocols(Array("TLSv1.2"))
        tls.startHandshake()
      case other => fail(s"not TLS: $other")
    })

  // 開く順番によらず、それぞれの MTP が、自分の方式で送って受けます
  private def exchange(plain: Listening, secure: Listening): Unit = {
    assertEquals(plain.send(plain, "plain"), "plain")
    assertEquals(secure.send(secure, "secure"), "secure")
    assertEquals(plain.send(plain, "plain again"), "plain again")
  }

  test("HTTPS の MTP の後に、HTTP の MTP を開ける") {
    Using.resource(https(TestCertificates.keyStore))(secure => {
      Using.resource(http)(exchange(_, secure))
    })
  }

  test("HTTP の MTP の後に HTTPS の MTP を開いても、HTTP で送れる") {
    Using.resource(http)(plain => {
      Using.resource(https(TestCertificates.keyStore))(exchange(plain, _))
    })
  }

  test("HTTPS の MTP ごとに、自分のプロファイルの証明書と、信用する相手を使う") {
    val (first, second) = (TestCertificates.keyStore, TestCertificates.keyStore)
    Using.resource(strict(first, second))(one => {
      Using.resource(strict(second, first))(other => {
        assertEquals(one.send(other, "to other"), "to other")
        assertEquals(other.send(one, "to one"), "to one")
      })
    })
  }

  test("証明書を求める MTP の後に開いた MTP は、指定が無ければ証明書を求めない") {
    val keyStore = TestCertificates.keyStore
    Using.resource(strict(keyStore, keyStore))(asking => {
      Using.resource(https(keyStore))(open => {
        // 拒否の通知を読む前に接続が閉じると、SSLHandshakeException になりません
        intercept[IOException](handshake(asking))
        handshake(open)
      })
    })
  }

  test("共有の HTTPSocketFactory も、HTTPS の後に HTTP に設定し直せる") {
    val factory = HTTPSocketFactory.getInstance
    def configure(scheme: String, profile: Profile): Unit =
      MessageTransportProtocol()
        .strToAddr(s"$scheme://127.0.0.1:7778/acc") match {
        case address: HTTPAddress => factory.configure(profile, address)
        case other                => fail(s"not HTTP: $other")
      }
    configure("https", secured(TestCertificates.keyStore))
    configure("http", profile())

    Using.resource(factory.createServerSocket("127.0.0.1", 0))({
      case tls: SSLServerSocket => fail(s"still TLS: $tls")
      case _                    => ()
    })
  }
}
