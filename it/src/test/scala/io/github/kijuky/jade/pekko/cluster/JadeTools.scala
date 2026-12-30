package io.github.kijuky.jade.pekko.cluster

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.scaladsl.*
import io.github.kijuky.jade.scaladsl.Performative as JadePerformative
import io.github.kijuky.jade.scaladsl.Service as JadeService
import jade.core.AID
import jade.core.Profile
import jade.core.ProfileImpl
import jade.core.Runtime as JadeRuntime
import jade.imtp.leap.LocalDispatcher
import jade.lang.acl.ACLMessage
import jade.wrapper.AgentContainer

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.util.logging.Level
import java.util.logging.Logger
import scala.annotation.tailrec
import scala.concurrent.Await
import scala.concurrent.Promise
import scala.concurrent.duration.*

/** オリジナルの JADE を同じ JVM で動かすテストのユーティリティです。 */
private[jade] object JadeTools {

  def jadeEcho: ScalaAgent =
    ScalaAgent {
      register(JadeService("echo", "jade-echo"))
      answer { case message @ JadePerformative.Request(content) =>
        message.reply(JadePerformative.Inform, s"jade:$content")
      }
    }

  def profile(main: Boolean, mainPort: Port): ProfileImpl = {
    val port = if (main) mainPort else ContainerTools.freePort
    val profile = ProfileImpl(main)
    profile.setParameter(Profile.MAIN_HOST, "127.0.0.1")
    profile.setParameter(Profile.MAIN_PORT, mainPort.toString)
    profile.setParameter(Profile.LOCAL_HOST, "127.0.0.1")
    profile.setParameter(Profile.LOCAL_PORT, port.toString)
    profile.setParameter(Profile.PLATFORM_ID, "net")
    profile.setParameter(
      Profile.FILE_DIR,
      s"${Files.createTempDirectory("jade")}/"
    )
    profile.setParameter("nomtp", "true")
    profile
  }

  /** jade-echo の居る、オリジナルの JADE のメインコンテナーを、JICP で `mainPort` に待ち受けて、同じ JVM で起動します。 */
  def echoMain(mainPort: Port): AgentContainer = {
    // JADE は起動と終了をログに出すので、テストの間は止めます
    Logger.getLogger("").setLevel(Level.OFF)
    val main = startMain(profile(true, mainPort))
    main.acceptNewAgent("jade-echo", JadeAgent(jadeEcho)).start()
    main
  }

  /** HTTP の MTP を `address` で待ち受ける、オリジナルの JADE のメインコンテナーを、同じ JVM で起動します。 */
  def httpMain(platform: String, address: String): AgentContainer = {
    val settings = profile(true, ContainerTools.freePort)
    settings.setParameter(Profile.PLATFORM_ID, platform)
    settings.setParameter("nomtp", "false")
    settings.setParameter(
      Profile.MTPS,
      s"jade.mtp.http.MessageTransportProtocol($address)"
    )
    startMain(settings)
  }

  private def startMain(settings: ProfileImpl): AgentContainer = {
    awaitClosed()
    val runtime = JadeRuntime.instance()
    runtime.setCloseVM(false)
    runtime.createMainContainer(settings)
  }

  /** JADE の停止は非同期です。前のテストの JADE が動いている間は、別の名前のプラットフォームを起動できないので、閉じるまで待ちます。 */
  def awaitClosed(): Unit = {
    awaitClosed(tries = 200)
  }

  @tailrec
  private def awaitClosed(tries: Int): Unit =
    if (tries > 0 && !LocalDispatcher.closed) {
      Thread.sleep(50)
      awaitClosed(tries - 1)
    }

  /** エンベロープで UTF-8 を指定します。指定が無いと、US-ASCII で書けないときだけ UTF-8 で送ります。 */
  def utf8(message: ACLMessage): ACLMessage = {
    message.setDefaultEnvelope()
    message.getEnvelope.setPayloadEncoding(StandardCharsets.UTF_8.name)
    message
  }

  def jadeAsks(
      container: AgentContainer,
      asker: String,
      to: String
  ): Option[String] = {
    val got = Promise[Option[String]]()
    val definition =
      ScalaAgent {
        oneShot {
          val receiver = AID(to, AID.ISLOCALNAME)
          val request =
            Message(JadePerformative.Request, Seq(receiver), "こんにちは")
          ask(request, 10.seconds)(reply => {
            got.success(reply.flatMap(_.content))
          })
        }
      }
    container.acceptNewAgent(asker, JadeAgent(definition)).start()
    Await.result(got.future, 30.seconds)
  }
}
