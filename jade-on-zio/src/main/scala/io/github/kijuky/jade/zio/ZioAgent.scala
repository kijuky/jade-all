package io.github.kijuky.jade.zio

import zio.Schedule
import zio.Scope
import zio.ZIO

/** エージェントの定義です。起動するたびに `run` を呼び、エージェントのファイバーで動かします。
  *
  * `run` が終わると、エージェントも終わります。`run` の中で `Scope` に結んだ資源は、エージェントが終わると解放されます。
  */
final class ZioAgent private (
    private[zio] val run: AgentContext => ZIO[Scope, Throwable, Any]
) {

  /** 失敗したら、`schedule` に従って `run` をやり直します。メールボックスは、そのまま引き継ぎます。
    *
    * Pekko の監督の再起動に当たります。やり直すたびに、前の `Scope` の資源は解放されます。
    */
  def restarting(schedule: Schedule[Any, Throwable, Any]): ZioAgent =
    ZioAgent(context => ZIO.scoped(run(context)).retry(schedule))
}

object ZioAgent {

  def apply(run: AgentContext => ZIO[Scope, Throwable, Any]): ZioAgent =
    new ZioAgent(run)
}
