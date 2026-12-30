package io.github.kijuky.jade.original

import test.common.TesterAgent

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.annotation.tailrec
import scala.io.Source as TextSource
import scala.jdk.CollectionConverters.*

/** 1 つの Tester を動かす、別の JVM です。閉じると、テストが起動した JADE も含めて強制終了します。 */
private[original] final class TesterProcess private (
    process: Process,
    log: Path
) extends AutoCloseable {
  // None は、プロセスの終わりです
  private val results = LinkedBlockingQueue[Option[TesterResult]]()

  Thread
    .ofVirtual()
    .start(() => {
      TextSource
        .fromInputStream(process.getInputStream, StandardCharsets.UTF_8.name)
        .getLines()
        .foreach(line => results.put(Some(TesterResult.parse(line))))
      results.put(None)
    })

  /** `name` のテストが終わるのを待ちます。結果は一覧の順に届くので、前のテストの結果は捨てます。 */
  @tailrec
  def result(name: String): Either[String, TesterResult] =
    Option(results.poll(TesterProcess.LimitSeconds, TimeUnit.SECONDS)) match {
      case None =>
        close()
        Left(s"no result in ${TesterProcess.LimitSeconds} seconds")
      case Some(None) =>
        results.put(None)
        Left("the tester ended")
      case Some(Some(found)) if found.name == name => Right(found)
      case _                                       => result(name)
    }

  /** `name` のテストを始めてからのログの末尾です。 */
  def output(name: String): String =
    Files
      .readString(log)
      .linesIterator
      .toSeq
      .reverse
      .takeWhile(_ != s"Executing test: $name")
      .take(TesterProcess.Shown)
      .reverse
      .mkString(s"===== $log =====\n", "\n", "\n")

  def close(): Unit = {
    val family = process.descendants().toList.asScala.toSeq :+ process.toHandle
    family.reverse.foreach(_.destroyForcibly())
    family.foreach(_.onExit().join())
  }
}

private[original] object TesterProcess {
  // 公式のテストには、1 分や 100 秒の期限を待つものがあります
  private val LimitSeconds = 240L

  // 表示するのは、出力の末尾だけです
  private val Shown = 100

  def start(tester: Class[? <: TesterAgent]): TesterProcess = {
    val directory = Files.createTempDirectory("jade-original")
    val log = directory.resolve("tester.log")
    val home = System.getProperty("java.home")
    val builder =
      ProcessBuilder(
        s"$home/bin/java",
        "-cp",
        TesterClasspath.prepare(directory),
        TesterMain.getClass.getName.stripSuffix("$"),
        tester.getName,
        log.toString
      ).directory(directory.toFile)
        .redirectError(ProcessBuilder.Redirect.INHERIT)
    // 枠組みは JAVA_HOME の java で、ほかの JADE を起動します
    builder.environment().put("JAVA_HOME", home)
    // 枠組みは Process.destroy で JADE を落とします。公式のテストは、Windows のように、すぐに落ちることを期待しています。
    // -Xrs が無いと、Linux と macOS では AMS の終了処理が動き、プラットフォーム全体が終わります
    builder.environment().put("JDK_JAVA_OPTIONS", "-Xrs")
    TesterProcess(builder.start(), log)
  }
}
