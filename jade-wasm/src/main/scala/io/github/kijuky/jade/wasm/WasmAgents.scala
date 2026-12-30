package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.wasm.common.AgentKind
import io.github.kijuky.jade.wasm.common.WasmHost
import jade.util.ObjectManager

import scala.jdk.CollectionConverters.*

/** JADE の `create-agent` で、クラス名の代わりに `AgentKind` を書いて起動できるようにします。 */
object WasmAgents {

  /** この JVM のコンテナーで、`host` の持っているモジュールを起動できるようにします。
    *
    * JADE の `ObjectManager` に登録します。JADE は、それをクラスより先に探します。返り値を閉じると、登録を外します。
    */
  def register(host: WasmHost): AutoCloseable = {
    val loader: ObjectManager.Loader =
      (name, properties) => {
        val entries =
          properties.asScala.toMap
            .removed(ObjectManager.CLASS_NAME)
            .map((key, value) => s"$key=$value")
        AgentKind
          .parse(entries.mkString(s"$name[", ",", "]"))
          .flatMap(host.find)
          // 無ければ null を返し、ほかの探し方に任せます
          .map(WasmAgent(host, _))
          .orNull
      }
    ObjectManager.addLoader(ObjectManager.AGENT_TYPE, loader)
    () => ObjectManager.removeLoader(ObjectManager.AGENT_TYPE, loader)
  }
}
