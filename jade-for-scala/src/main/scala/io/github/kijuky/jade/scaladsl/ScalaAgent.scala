package io.github.kijuky.jade.scaladsl

/** エージェントの定義です。`val echo = ScalaAgent { ... }` のように作り、`Platform.start` で起動します。
  *
  * `behaviour` は起動したエージェントの `setup` で実行します。中では `register` や `onMessage` などの関数が使えます。
  * 1 つの定義から、何度でも起動できます。
  */
final class ScalaAgent(behaviour: JadeAgent ?=> Unit) {
  private[scaladsl] def setup(agent: JadeAgent): Unit = {
    behaviour(using agent)
  }
}
