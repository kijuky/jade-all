package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.replication.Follower
import io.github.kijuky.jade.common.jicp.replication.Snapshot
import io.github.kijuky.jade.common.runtime.Engine
import io.github.kijuky.jade.pekko.assembly.Scopes
import io.github.kijuky.jade.pekko.jicp.codec.JicpTransport

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Failure

/** バックアップのメインコンテナーです。[[PekkoPlatform.standby]] で作ります。
  *
  * @param takenOver メインコンテナーを引き継ぐと、そのコンテナーで完了します
  */
final class Standby private (
    val takenOver: Future[PekkoPlatform],
    leave: () => Unit
) extends AutoCloseable {

  /** 監視をやめます。引き継いだ後のコンテナーは、閉じません。 */
  override def close(): Unit = {
    // 引き継いだ後のバックアップのノードは、そのコンテナーを閉じるときに終了します
    if (!takenOver.isCompleted) {
      leave()
    }
  }
}

private[pekko] object Standby {

  def watch(
      scopes: Scopes,
      leader: Endpoint,
      host: Host,
      security: Security
  )(
      promote: Snapshot => Future[PekkoPlatform]
  ): Future[Standby] = {
    val scope = scopes.open("jade-standby")
    given Engine = scope.engine
    val bind: JicpLink.Bind =
      JicpTransport.bind(Endpoint(host, Port.Any), security, scope.engine.warn)(
        _
      )(using scope)
    Follower
      .watch(leader, bind)
      .map(watching => {
        def leave(): Unit = {
          watching
            .leave()
            .onComplete(_ => scope.close())(using
              ExecutionContext.parasitic
            )
        }
        val takenOver =
          watching.lost.flatMap(promote)(using ExecutionContext.parasitic)
        takenOver.foreach(platform => {
          platform.whenClosed.foreach(_ => leave())(using
            ExecutionContext.parasitic
          )
        })(using ExecutionContext.parasitic)
        Standby(takenOver, () => leave())
      })(using ExecutionContext.parasitic)
      // 監視を始められなければ、起動したものを残しません
      .andThen({ case Failure(_) => scope.close() })(using
        ExecutionContext.parasitic
      )
  }
}
