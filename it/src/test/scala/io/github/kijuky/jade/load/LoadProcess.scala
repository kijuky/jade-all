package io.github.kijuky.jade.load

import java.io.PrintStream
import scala.io.Source as TextSource

/** 負荷テストの [[LoadWorker]] を、別の JVM で動かします。閉じると、強制終了します。 */
private[load] final class LoadProcess private (process: Process)
    extends AutoCloseable {
  private val input = PrintStream(process.getOutputStream, true)

  // プラットフォームのログと混ざるので、印の付いた行だけを読みます
  private val lines =
    TextSource
      .fromInputStream(process.getInputStream)
      .getLines()
      .flatMap(line => Option(line).filter(_.startsWith(LoadProcess.Mark)))
      .map(_.stripPrefix(LoadProcess.Mark))

  /** 終わるまでに書く行です。 */
  def output: Iterator[String] = lines

  /** 1 行を渡し、次に書く行を返します。 */
  def ask(question: String): String = {
    input.println(question)
    next()
  }

  def next(): String =
    lines.nextOption().getOrElse(sys.error("the process ended"))

  /** 終わるのを待ち、問題が無かったかどうかを返します。 */
  def succeeded: Boolean =
    process.waitFor() == 0

  def close(): Unit = {
    process.destroyForcibly().waitFor()
    ()
  }
}

private[load] object LoadProcess {
  private val Mark = "LOAD "

  def report(line: String): Unit =
    println(s"$Mark$line")

  def start(settings: LoadSettings): LoadProcess = {
    val command =
      Seq(
        s"${System.getProperty("java.home")}/bin/java",
        "-Xmx1g",
        // 警告をすべて書くと、ログの量が負荷になります
        "-Dorg.slf4j.simpleLogger.defaultLogLevel=off",
        "-cp",
        System.getProperty("java.class.path"),
        LoadWorker.getClass.getName.stripSuffix("$")
      ) ++ settings.arguments
    new LoadProcess(
      ProcessBuilder(command*)
        .redirectError(ProcessBuilder.Redirect.INHERIT)
        .start()
    )
  }
}
