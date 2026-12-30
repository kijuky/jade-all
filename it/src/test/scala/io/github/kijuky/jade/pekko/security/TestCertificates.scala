package io.github.kijuky.jade.pekko.security

import java.nio.file.Files
import java.nio.file.Path
import java.security.KeyStore
import java.security.SecureRandom
import java.util.concurrent.ConcurrentLinkedQueue
import javax.net.ssl.KeyManagerFactory
import javax.net.ssl.SSLContext
import javax.net.ssl.TrustManagerFactory
import scala.sys.process.Process
import scala.sys.process.ProcessLogger
import scala.util.Using

/** テストで使う証明書です。 */
object TestCertificates {

  val password = "changeit"

  // 127.0.0.1 向けの自己署名の証明書を、テストのたびに作ります
  def keyStore: Path = {
    val file = Files.createTempDirectory("tls").resolve("key.jks")
    val keytool = s"${System.getProperty("java.home")}/bin/keytool"
    // keytool の出力は、失敗したときだけ表示します
    val output = ConcurrentLinkedQueue[String]()
    val status =
      Process(
        Seq(
          keytool,
          "-genkeypair",
          "-keyalg",
          "RSA",
          "-alias",
          "test",
          "-dname",
          "CN=127.0.0.1",
          "-ext",
          "SAN=ip:127.0.0.1",
          "-validity",
          "1",
          "-storetype",
          "JKS",
          "-keypass",
          password,
          "-storepass",
          password,
          "-keystore",
          file.toString
        )
      ).!(ProcessLogger(line => {
        output.add(line)
        ()
      }))
    assert(status == 0, s"keytool failed: $status $output")
    file
  }

  /** JADE の JICPSPeer に、鍵と信頼する証明書を渡す設定です。JVM の設定から読みます。 */
  def jvmOptions(file: Path): Seq[String] =
    Map(
      "keyStore" -> file.toString,
      "keyStorePassword" -> password,
      "trustStore" -> file.toString,
      "trustStorePassword" -> password
    ).map((name, value) => s"-Djavax.net.ssl.$name=$value").toSeq

  def context(file: Path): SSLContext = {
    val store = KeyStore.getInstance("JKS")
    Using.resource(Files.newInputStream(file))(
      store.load(_, password.toCharArray)
    )
    val keys =
      KeyManagerFactory.getInstance(KeyManagerFactory.getDefaultAlgorithm)
    keys.init(store, password.toCharArray)
    val trust =
      TrustManagerFactory.getInstance(TrustManagerFactory.getDefaultAlgorithm)
    trust.init(store)
    val context = SSLContext.getInstance("TLS")
    context.init(keys.getKeyManagers, trust.getTrustManagers, SecureRandom())
    context
  }
}
