package io.github.kijuky.jade.pekko.interop

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.scaladsl.*
import jade.core.Agent
import org.apache.commons.codec.binary.Base64

import java.io.File
import java.net.URLClassLoader
import java.nio.file.Files
import java.nio.file.Path
import java.util.concurrent.ConcurrentLinkedQueue
import scala.Predef
import scala.jdk.CollectionConverters.*
import scala.runtime.LazyVals

/** オリジナルの JADE を、別の JVM で起動します。 */
private[jade] object JadeProcesses {
  // テストの JVM の java.class.path には全部が入っていないので、使うクラスの置き場所を集めます
  // IIOP の MTP が使う CORBA の実装は、JADE の依存なので、テストのクラスローダーから集めます
  def classpath: String = {
    val loaders =
      Iterator
        .iterate(Option(getClass.getClassLoader))(
          _.flatMap(loader => Option(loader.getParent))
        )
        .takeWhile(_.isDefined)
        .flatten
    val loaded =
      loaders.toSeq.flatMap({
        case urls: URLClassLoader => urls.getURLs.toSeq.map(_.toURI)
        case _                    => Nil
      })
    val own =
      Seq(
        classOf[Agent],
        classOf[JadeEchoAgent],
        classOf[ScalaAgent],
        classOf[Base64],
        Predef.getClass,
        LazyVals.getClass
      ).map(_.getProtectionDomain.getCodeSource.getLocation.toURI)
    (own ++ loaded).distinct
      .map(Path.of(_).toString)
      .mkString(File.pathSeparator)
  }

  // 同じ JVM の JADE は状態が残るので、参加する側の JADE は別の JVM で起動します
  def startJadeContainer(mainPort: Port, agents: String): Process =
    boot(
      Seq(
        "-container",
        "-host",
        "127.0.0.1",
        "-port",
        mainPort.toString,
        "-local-host",
        "127.0.0.1",
        "-local-port",
        ContainerTools.freePort.toString,
        "-agents",
        agents
      )
    )

  // 起動した JADE の出力の置き場所です。テストが落ちたら表示します
  private val logs = ConcurrentLinkedQueue[Path]()

  // 表示するのは、出力の末尾だけです
  private val Shown = 100

  /** 前に呼んだ後に起動した JADE の出力です。 */
  def outputs(): Seq[String] =
    Iterator
      .continually(Option(logs.poll()))
      .takeWhile(_.nonEmpty)
      .flatten
      .map(log => {
        val lines = Files.readAllLines(log).asScala.takeRight(Shown)
        lines.mkString(s"===== $log =====\n", "\n", "\n")
      })
      .toSeq

  /** `jade.Boot` を別の JVM で起動します。 */
  def boot(options: Seq[String]): Process =
    boot(Nil, options)

  def boot(jvmOptions: Seq[String], options: Seq[String]): Process = {
    val directory = Files.createTempDirectory("jade")
    run(
      directory,
      jvmOptions,
      "jade.Boot",
      Seq("-file-dir", s"$directory/") ++
        // 画面の初期化は、たくさん起動すると止まることがあるので、しません
        Seq("-no-display", "true") ++
        options
    )
  }

  /** テストのクラスパスにある `mainClass` を別の JVM で起動します。JADE のほかの、強制終了させるプラットフォームに使います。 */
  def main(mainClass: String, arguments: String*): Process =
    run(Files.createTempDirectory("platform"), Nil, mainClass, arguments)

  private def run(
      directory: Path,
      jvmOptions: Seq[String],
      mainClass: String,
      arguments: Seq[String]
  ): Process = {
    val java = s"${System.getProperty("java.home")}/bin/java"
    val command =
      (java +: jvmOptions) ++ Seq("-cp", classpath, mainClass) ++ arguments
    val log = directory.resolve("jade.log")
    logs.add(log)
    ProcessBuilder(command*)
      .redirectErrorStream(true)
      .redirectOutput(log.toFile)
      .start()
  }

  def jadeResource(process: Process): AutoCloseable =
    () => {
      process.destroy()
      process.waitFor()
    }
}
