package io.github.kijuky.jade

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.cluster.JadeTools
import io.github.kijuky.jade.pekko.interop.agents.JadeMobileAgent
import io.github.kijuky.jade.scaladsl.*
import jade.core.Agent
import jade.core.ContainerID
import jade.core.Profile
import jade.core.Runtime as JadeRuntime
import jade.core.ServiceHelper
import jade.core.mobility.AgentMobilityHelper
import jade.core.mobility.AgentMobilityService
import jade.wrapper.AgentContainer

import java.net.URLClassLoader
import java.nio.file.Files
import java.util.logging.Level
import java.util.logging.Logger
import javax.tools.ToolProvider
import scala.concurrent.Promise
import scala.concurrent.duration.*
import scala.util.Try
import scala.util.Using

/** アプリのクラスローダーにだけある、`Cargo` というクラスです。JADE のクラスローダーからは見えません。 */
private object AppClasses {
  val loader: URLClassLoader = {
    val directory = Files.createTempDirectory("app")
    val source = directory.resolve("Cargo.java")
    Files.writeString(
      source,
      "public record Cargo() implements java.io.Serializable {}"
    )
    val options = Seq("-d", directory.toString, source.toString)
    val compiler = ToolProvider.getSystemJavaCompiler
    val status = compiler.run(System.in, System.out, System.err, options*)
    require(status == 0, "Cargo does not compile")
    URLClassLoader(Array(directory.toUri.toURL), classOf[Agent].getClassLoader)
  }

  def cargo: Any =
    loader.loadClass("Cargo").getConstructor().newInstance()
}

/** アプリのクラスローダーにあるクラスも渡す、移動のサービスです。 */
class AppMobilityService extends AgentMobilityService {
  override protected def fetchClassFile(
      className: String,
      agentName: String
  ): Array[Byte] = {
    val path = s"${className.replace('.', '/')}.class"
    Option(AppClasses.loader.findResource(path)) match {
      case Some(url) => Using.resource(url.openStream())(_.readAllBytes())
      case None      => super.fetchClassFile(className, agentName)
    }
  }
}

/** `cargo` を持ったまま移るエージェントです。 */
class JadeCarrier(val cargo: Any) extends JadeMobileAgent {
  // 移ったことの通知は、受け取る相手が居ないので、送りません
  override protected def afterMove(): Unit = ()
}

/** 移動するエージェントのクラスの探し方を、`AgentMobilityService` のサブクラスで差し替えます。 */
class MobilityServiceSuite extends munit.FunSuite {
  override val munitTimeout: FiniteDuration = 90.seconds

  Logger.getLogger("").setLevel(Level.OFF)

  private type Mobility = Class[? <: AgentMobilityService]

  private def join(
      name: String,
      port: Port,
      mobility: Mobility
  ): AgentContainer = {
    val profile = JadeTools.profile(false, port)
    profile.setParameter(Profile.CONTAINER_NAME, name)
    profile.setParameter(Profile.SERVICES, mobility.getName)
    JadeRuntime.instance().createAgentContainer(profile)
  }

  /** メインコンテナー、`mobility` でクラスを渡す `left`、差し替えていない `right` を起動します。 */
  private def withContainers[A](mobility: Mobility)(
      body: (AgentContainer, AgentContainer, AgentContainer) => A
  ): A = {
    val port = ContainerTools.freePort
    JadeTools.awaitClosed()
    JadeRuntime.instance().setCloseVM(false)
    val main =
      JadeRuntime.instance().createMainContainer(JadeTools.profile(true, port))
    val platform: AutoCloseable = () => main.getPlatformController.kill()
    Using.resource(platform)(_ => {
      val left = join("left", port, mobility)
      val right = join("right", port, classOf[AgentMobilityService])
      body(main, left, right)
    })
  }

  /** `Cargo` を持ったエージェントを `left` から `right` に移そうとした後に、居るコンテナーです。 */
  private def movedTo(mobility: Mobility): Option[String] =
    withContainers(mobility)((main, left, _) => {
      val carrier =
        left.acceptNewAgent("carrier", JadeCarrier(AppClasses.cargo))
      carrier.start()
      assertEquals(JadeTools.jadeAsks(main, "before", "carrier"), Some("left"))
      val destination = ContainerID()
      destination.setName("right")
      carrier.move(destination)
      JadeTools.jadeAsks(main, "after", "carrier")
    })

  /** `left` からだけクラスを取り寄せるクラスローダーです。 */
  private def fromLeft(helper: ServiceHelper): ClassLoader =
    helper match {
      case mobility: AgentMobilityHelper =>
        mobility.getContainerClassLoader(
          "left",
          ClassLoader.getPlatformClassLoader
        )
      case other => fail(s"not a mobility helper: $other")
    }

  private def loaderIn(container: AgentContainer): ClassLoader = {
    val made = Promise[ClassLoader]()
    val definition =
      ScalaAgent {
        oneShot {
          val helper = Try(self.getHelper(AgentMobilityHelper.NAME))
          made.complete(helper.map(fromLeft))
        }
      }
    container.acceptNewAgent("loading", JadeAgent(definition)).start()
    ContainerTools.await(made.future)
  }

  test("差し替えると、JADE のクラスローダーに無いクラスのオブジェクトを持ったまま移れる") {
    assertEquals(movedTo(classOf[AppMobilityService]), Some("right"))
  }

  test("差し替えなければ、今までと同じく、移れずに元のコンテナーで続く") {
    assertEquals(movedTo(classOf[AgentMobilityService]), Some("left"))
  }

  test("差し替えなければ、今までと同じく、JADE のクラスローダーにあるクラスだけを渡す") {
    withContainers(classOf[AgentMobilityService])((_, _, right) => {
      val loader = loaderIn(right)
      intercept[ClassNotFoundException](loader.loadClass("Cargo"))
      val found = loader.loadClass(classOf[JadeMobileAgent].getName)
      assertEquals(found.getClassLoader, loader)
    })
  }
}
