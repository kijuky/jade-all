package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.cluster.JadeTools
import io.github.kijuky.jade.pekko.wasm.WasmAgents as PekkoWasm
import io.github.kijuky.jade.wasm.common.AgentStore
import io.github.kijuky.jade.wasm.common.Counter
import io.github.kijuky.jade.wasm.common.Limits
import io.github.kijuky.jade.wasm.common.WasmHost
import io.github.kijuky.jade.wasm.common.runtime.EndiveRuntime
import io.github.kijuky.jade.zio.ZioPlatform
import io.github.kijuky.jade.zio.ZioTesting
import io.github.kijuky.jade.zio.wasm.WasmAgents as ZioWasm
import zio.Duration
import zio.ZIO

import java.nio.file.Files
import java.nio.file.Path
import scala.concurrent.duration.*

/** [[CrashHost]] が、別の JVM で動かす中身です。 */
object CrashMain {

  /** 起動し終えると `ready` を作り、強制終了されるまで動き続けます。 */
  def main(arguments: Array[String]): Unit =
    arguments match {
      case Array(kind, port, directory, stuckAt) =>
        run(kind, Port(port.toInt), Path.of(directory), stuckAt)
      case _ => throw IllegalArgumentException(arguments.mkString(" "))
    }

  private def run(
      kind: String,
      port: Port,
      directory: Path,
      stuckAt: String
  ): Unit = {
    val store =
      CrashHost.StickingStore(
        AgentStore.directory(directory.resolve("agents")),
        stuckAt,
        directory.resolve("stuck")
      )
    val host =
      WasmHost(
        EndiveRuntime,
        WasmHosts.admitting(Counter.code, "jade", "pekko", "net"),
        CrashMain.limits,
        store
      )
    val dock = WasmHosts.dock
    def ready(): Unit = Files.createFile(directory.resolve("ready"))
    kind match {
      case "jade" =>
        JadeTools
          .httpMain("far", s"http://127.0.0.1:$port/acc")
          .acceptNewAgent(dock, WasmDock(host))
          .start()
        ready()
      case "pekko" =>
        val far =
          ContainerTools.await(PekkoPlatform.start(PlatformName("far"), port))
        ContainerTools.await(far.spawn(dock, PekkoWasm.dock(far, host)))
        ready()
      case "container" =>
        JadeNet.join("right", port, host)
        ready()
      case "counter" =>
        val stuck = directory.resolve("stuck")
        val committed =
          () => {
            if (stuckAt == "committed") {
              Files.createFile(stuck)
              Thread.sleep(Long.MaxValue)
            }
          }
        JadeNet
          .join("right", port, host)
          .acceptNewAgent(
            "counter",
            CommittingAgent(host, Counter.code, committed)
          )
          .start()
        ready()
      case "zio" =>
        ZioTesting.run(Duration.fromSeconds(600))(for {
          far <-
            ZioPlatform.start(PlatformName("far"), Endpoint.loopback(port))
          _ <- far.spawn(dock, ZioWasm.dock(far, host))
          _ <- ZIO.attempt(ready())
          _ <- ZIO.never
        } yield ())
    }
    Thread.sleep(Long.MaxValue)
  }

  /** 相手が落ちたことに早く気づくように、待つ時間を短くします。 */
  val limits: Limits =
    Limits.standard.copy(answer = 4.seconds, resend = 500.millis)
}
