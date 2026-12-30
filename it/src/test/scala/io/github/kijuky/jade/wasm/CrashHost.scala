package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.wasm.common.AgentStore
import scodec.bits.ByteVector

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import java.util.concurrent.TimeUnit
import scala.annotation.tailrec

/** 別の JVM で動く、受け入れエージェントの居るプラットフォーム `far` です。強制終了しても、同じ場所から起動し直せます。
  *
  * @param port 待ち受けるポートです。`right` のコンテナーなら、参加する先のポートです
  */
private[jade] final class CrashHost(port: Port) {
  private val directory = Files.createTempDirectory("far")

  def agent(name: String): AgentId =
    AgentId(
      s"$name@far",
      Seq(TransportAddress(s"http://127.0.0.1:$port/acc"))
    )

  /** 起動し終えるまで待ちます。
    *
    * @param kind `jade`、`pekko`、`zio` のプラットフォームか、JADE のコンテナーの `container` です。`counter` は、カウンターも居るコンテナーです
    * @param stuckAt ここまで来たら、そこで止まります。`awaited before` なら、[[CrashHost.stages]] の `awaited` を残す直前です。空なら止まりません
    */
  def start(kind: String, stuckAt: String): CrashHost.Running = {
    val ready = directory.resolve("ready")
    val stuck = directory.resolve("stuck")
    Seq(ready, stuck).foreach(Files.deleteIfExists)
    val log = directory.resolve("log")
    val process =
      ProcessBuilder(
        s"${System.getProperty("java.home")}/bin/java",
        "-cp",
        JadeProcesses.classpath,
        CrashMain.getClass.getName.stripSuffix("$"),
        kind,
        port.toString,
        directory.toString,
        stuckAt
      ).redirectErrorStream(true).redirectOutput(log.toFile).start()
    val running = CrashHost.Running(process, stuck, log)
    running.await(ready)
    running
  }
}

private[jade] object CrashHost {
  final class Running(process: Process, stuck: Path, log: Path)
      extends AutoCloseable {

    /** 決めた所で止まるのを待ってから、強制終了します。後片付けは動きません。 */
    def killWhenStuck(): Unit = {
      await(stuck)
      close()
    }

    /** ここで強制終了します。 */
    def kill(): Unit = {
      Files.createFile(stuck)
      close()
    }

    def output: String = Files.readString(log)

    override def close(): Unit = {
      process.destroyForcibly().waitFor(30, TimeUnit.SECONDS)
    }

    @tailrec
    def await(file: Path): Unit =
      if (!Files.exists(file)) {
        if (!process.isAlive) sys.error(output)
        Thread.sleep(20)
        await(file)
      }
  }

  /** 残す段階の名前と、残した文の中の目印です。 */
  val stages: Map[String, Seq[String]] =
    Map(
      "awaited" -> Seq(":stage (awaited"),
      "settled" -> Seq(":stage (staying"),
      "crossing" -> Seq(":stage (crossing"),
      "leaving" -> Seq(":stage (leaving"),
      "departed" -> Seq(":stage (gone", ":confirmed \"false\""),
      "confirmed" -> Seq(":stage (gone", ":confirmed \"true\"")
    )

  /** `stuckAt` まで来たら、`stuck` を作って、強制終了されるまで止まります。 */
  final class StickingStore(store: AgentStore, stuckAt: String, stuck: Path)
      extends AgentStore {
    export store.close
    export store.read

    private def stop(): Unit = {
      Files.createFile(stuck)
      Thread.sleep(Long.MaxValue)
    }

    override def remove(key: String): Unit = {
      if (stuckAt == "removed before") stop()
      store.remove(key)
    }

    override def write(key: String, data: ByteVector): Unit = {
      val text = String(data.toArray, StandardCharsets.ISO_8859_1)
      def passing(when: String): Unit = {
        val here =
          stages.exists((stage, marks) => {
            stuckAt == s"$stage $when" && marks.forall(text.contains)
          })
        if (here) stop()
      }
      passing("before")
      store.write(key, data)
      passing("after")
    }
  }
}
