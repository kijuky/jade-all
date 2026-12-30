package io.github.kijuky.jade.pekko.interop

import io.github.kijuky.jade.pekko.cluster.ContainerTools

import java.io.File
import java.nio.file.Files
import java.nio.file.Path
import scala.annotation.tailrec
import scala.util.Failure
import scala.util.Try

/** IIOP の MTP を持つ、オリジナルの JADE のプラットフォーム `corba` です。`answerer` が、尋ねると答えます。
  *
  * @param address IIOP の MTP のアドレスです
  */
private[jade] final class JadeCorba private (
    process: Process,
    val address: String
) extends AutoCloseable {

  override def close(): Unit =
    JadeProcesses.jadeResource(process).close()
}

private[jade] object JadeCorba {

  /** @param agents `answerer` のほかに起動する、`-agents` の書き方のエージェントです */
  def start(agents: String*): JadeCorba = {
    val directory = Files.createTempDirectory("iiop")
    // MTP のアドレスは、エージェントより先に書かれます
    val ready = directory.resolve("ready")
    val process = boot(directory, ready, agents)
    val address =
      Try({
        awaitFile(ready.toFile, 60)
        mtpAddress(directory.resolve("MTPs-Main-Container.txt").toFile, 60)
      })
    address
      .recoverWith(error => {
        JadeProcesses.jadeResource(process).close()
        Failure(error)
      })
      .map(JadeCorba(process, _))
      .fold(throw _, identity)
  }

  private def boot(
      directory: Path,
      ready: Path,
      agents: Seq[String]
  ): Process = {
    val port = ContainerTools.freePort.toString
    val answerer = s"answerer:${classOf[JadeEchoAgent].getName}"
    val last = s"ready:${classOf[JadeReadyAgent].getName}($ready)"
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
        "corba",
        "-file-dir",
        s"$directory/",
        "-mtp",
        "jade.mtp.iiop.MessageTransportProtocol",
        "-agents",
        ((answerer +: agents) :+ last).mkString(";")
      )
    )
  }

  // JADE は起動すると、MTP のアドレスをファイルに書きます
  @tailrec
  private def mtpAddress(file: File, tries: Int): String = {
    val lines =
      Option
        .when(file.exists)(Files.readString(file.toPath))
        .flatMap(_.linesIterator.find(_.startsWith("IOR:")))
    // getOrElse の中で呼ぶと末尾再帰にならないので、match で分けます
    lines match {
      case Some(found) => found
      case None        =>
        assert(tries > 0, s"no IIOP address in $file")
        Thread.sleep(500)
        mtpAddress(file, tries - 1)
    }
  }

  @tailrec
  private def awaitFile(file: File, tries: Int): Unit =
    if (!file.exists) {
      assert(tries > 0, s"$file does not appear")
      Thread.sleep(500)
      awaitFile(file, tries - 1)
    }
}
