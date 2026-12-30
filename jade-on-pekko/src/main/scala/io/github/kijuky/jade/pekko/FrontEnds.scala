package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.pekko.assembly.Scope
import io.github.kijuky.jade.pekko.assembly.Scopes
import io.github.kijuky.jade.pekko.jicp.frontend.FrontEndServer
import org.apache.pekko.actor.ClassicActorSystemProvider

/** JADE の分割コンテナーの BackEnd を受け持ちます。[[FrontEnds.serve]] で作ります。
  *
  * FrontEnd（`jade.MicroBoot` など）の `-host` と `-port` に、このエンドポイントを指定します。FrontEnd ごとに、 メインコンテナーに 1 つのコンテナーとして参加します。
  * 接続が切れると、FrontEnd の指定する時間だけ待ってから、そのコンテナーを閉じます。
  */
final class FrontEnds private[pekko] (
    server: FrontEndServer,
    scope: Scope
) extends AutoCloseable {

  val port: Port = server.port

  override def close(): Unit = {
    server.close()
    scope.close()
  }
}

object FrontEnds extends FrontEndServing {
  private[pekko] override val scopes: Scopes = Scopes.owned

  /** `system` の上で受け付けます。`system` は利用する側のもので、閉じても止めません。 */
  def on(system: ClassicActorSystemProvider): FrontEndEntries =
    FrontEndEntries(Scopes.on(system))
}
