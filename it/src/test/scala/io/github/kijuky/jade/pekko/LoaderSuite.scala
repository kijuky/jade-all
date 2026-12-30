package io.github.kijuky.jade.pekko

import com.typesafe.config.ConfigFactory
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.ActorSystem

import java.io.File
import java.net.URLClassLoader
import java.nio.file.Files
import java.nio.file.Path
import scala.sys.process.Process
import scala.util.Using

/** アプリのクラスが、ライブラリーより子のクラスローダーにだけある場合です。Play の開発モードがこの形です。 */
class LoaderSuite extends munit.FunSuite {

  private def source: String = {
    val provider = classOf[PekkoAgentProvider].getName
    val agent = classOf[PekkoAgent].getName
    val echo = classOf[EchoProvider].getName
    val arguments = s"${classOf[Seq[?]].getName}<String> arguments"
    s"""public class AppProvider implements $provider {
       |  public $agent agent($arguments) {
       |    return new $echo().agent(arguments);
       |  }
       |}
       |""".stripMargin
  }

  private def location(used: Class[?]): String =
    Path.of(used.getProtectionDomain.getCodeSource.getLocation.toURI).toString

  // AppProvider は、テストのクラスパスに無い場所にコンパイルします
  private def appLoader: URLClassLoader = {
    val directory = Files.createTempDirectory("app")
    val file = Files.writeString(directory.resolve("AppProvider.java"), source)
    val classpath =
      Seq(
        classOf[PekkoAgentProvider],
        classOf[EchoProvider],
        classOf[Option[?]]
      ).map(location).distinct.mkString(File.pathSeparator)
    val javac = s"${System.getProperty("java.home")}/bin/javac"
    val status =
      Process(
        Seq(
          javac,
          "-cp",
          classpath,
          "-d",
          directory.toString,
          file.toString
        )
      ).!
    assertEquals(status, 0)
    URLClassLoader(
      Array(directory.toUri.toURL),
      classOf[PekkoAgentProvider].getClassLoader
    )
  }

  test("ActorSystem のクラスローダーにだけあるクラスも、create-agent で作れる") {
    val system = ActorSystem("loader", ConfigFactory.load(), appLoader)
    try {
      Using.resource(
        ContainerTools.await(
          PekkoPlatform.on(system).start(PlatformName("app"), Port.Any)
        )
      )(platform => {
        val arguments =
          ":agent-name made :class-name AppProvider " +
            ":container (container-ID :name Main-Container)"

        assertEquals(
          CreateAgentRequest(platform, arguments),
          Some(Performative.Inform)
        )
      })
    } finally {
      ContainerTools.await(system.terminate())
      ()
    }
  }
}
