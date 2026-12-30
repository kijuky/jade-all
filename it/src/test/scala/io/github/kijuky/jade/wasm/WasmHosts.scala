package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.cluster.JadeTools
import io.github.kijuky.jade.pekko.wasm.WasmAgents as PekkoWasm
import io.github.kijuky.jade.wasm.common.Admission
import io.github.kijuky.jade.wasm.common.AgentCode
import io.github.kijuky.jade.wasm.common.Counter
import io.github.kijuky.jade.wasm.common.Limits
import io.github.kijuky.jade.wasm.common.WasmHost
import io.github.kijuky.jade.wasm.common.runtime.EndiveRuntime
import io.github.kijuky.jade.zio.ZioPlatform
import io.github.kijuky.jade.zio.ZioTesting
import io.github.kijuky.jade.zio.wasm.WasmAgents as ZioWasm
import jade.wrapper.AgentContainer
import zio.Scope
import zio.ZIO

import java.util.logging.Level
import java.util.logging.Logger
import scala.util.Try
import scala.util.Using

/** 結合テストの、WASM のエージェントの設定です。 */
private[jade] object WasmHosts {

  /** 受け入れエージェントの名前です。 */
  val dock: LocalName = LocalName("wasm-dock")

  /** `platforms` から来る、`code` だけを受け入れます。 */
  def accepting(code: AgentCode, platforms: String*): WasmHost =
    WasmHost(EndiveRuntime, admitting(code, platforms*), Limits.standard)

  def admitting(code: AgentCode, platforms: String*): Admission =
    platforms.foldLeft(Admission.none)((rules, platform) => {
      rules.allow(PlatformName(platform), code.kind.hash, Counter.permissions*)
    })

  def accepting(platforms: String*): WasmHost =
    accepting(Counter.code, platforms*)

  /** 受け入れエージェントの居る、JADE と Pekko のプラットフォームです。 */
  def between(jadeHost: WasmHost, pekkoHost: WasmHost)(
      body: (AgentContainer, String => AgentId, PekkoPlatform, Judge) => Unit
  ): Unit = {
    Logger.getLogger("").setLevel(Level.OFF)
    val address = s"http://127.0.0.1:${ContainerTools.freePort}/acc"
    val jade = JadeTools.httpMain("jade", address)
    Using.resource[AutoCloseable, Unit](() => {
      // テストの中で、先に止めていることもあります
      Try(jade.getPlatformController.kill())
    })(_ => {
      jade.acceptNewAgent(dock, WasmDock(jadeHost)).start()
      Using.resource(
        ContainerTools.await(
          PekkoPlatform.start(PlatformName("pekko"), port = Port.Any)
        )
      )(pekko => {
        ContainerTools.await(
          pekko.spawn(dock, PekkoWasm.dock(pekko, pekkoHost))
        )
        val jadeId: String => AgentId =
          name => AgentId(s"$name@jade", Seq(TransportAddress(address)))
        body(jade, jadeId, pekko, Judge(pekko))
      })
    })
  }

  /** 受け入れエージェントの居る、ZIO のプラットフォームです。`body` には、受け入れエージェントの ID も渡します。 */
  def onZio(host: WasmHost)(
      body: (ZioPlatform, AgentId) => ZIO[Scope, Throwable, Unit]
  ): Unit =
    ZioTesting.run(for {
      zio <-
        ZioPlatform.start(PlatformName("zio"), Endpoint.loopback(Port.Any))
      zioDock <- zio.spawn(dock, ZioWasm.dock(zio, host))
      _ <- body(zio, zioDock)
    } yield ())
}

/** 別の JVM の JADE が、クラス名で起動する受け入れエージェントです。 */
class RemoteDock extends WasmDock(WasmHosts.accepting("jade", "pekko"))
