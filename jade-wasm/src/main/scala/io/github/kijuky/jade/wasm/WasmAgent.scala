package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.wasm.common.AgentCode
import io.github.kijuky.jade.wasm.common.WasmHost

/** WASM のモジュールを動かす、JADE のエージェントです。JADE の起動の引数は、文字列にしてモジュールに渡します。
  *
  * JADE の起動オプションのようにクラス名でエージェントを指定するときは、引数なしのクラスで継承します。
  */
class WasmAgent(host: WasmHost, code: AgentCode)
    extends AutomatonAgent(agent => {
      val arguments = Option(agent.getArguments).toSeq.flatten.map(_.toString)
      host.agent(agent.id, code, arguments)
    })

/** 移動してくるエージェントを受け入れる、受け入れエージェントです。`host` の `admission` が許すものだけを、このコンテナーで起動します。
  *
  * 同じプラットフォームのほかのコンテナーから、`doMove`、`doClone` や AMS の依頼で来るものも、同じように受け入れます。コンテナーごとに、別の `host` を渡します。
  */
class WasmDock(host: WasmHost)
    extends AutomatonAgent(agent => Right(host.dock(agent.id, agent.idOf))) {
  override private[wasm] def onSetup(): Unit = {
    Site.open(host, this)
  }

  override private[wasm] def onTakeDown(): Unit = {
    Site.close(this)
  }
}
