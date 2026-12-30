package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.security.Login
import io.github.kijuky.jade.pekko.assembly.Scopes
import io.github.kijuky.jade.pekko.jicp.frontend.FrontEndServer
import io.github.kijuky.jade.pekko.jicp.frontend.SplitJoining

import java.time.Clock
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Failure

/** [[FrontEnds]] を作るエントリーポイントです。 */
trait FrontEndServing {

  private[pekko] def scopes: Scopes

  /** @param leader
    *   参加するメインコンテナーです。JADE のものでもかまいません
    * @param at
    *   FrontEnd が接続する待ち受けです。ポートが [[Port.Any]] なら、空いているポートを使います
    */
  def serve(leader: Endpoint, at: Endpoint)(using
      clock: Clock
  ): Future[FrontEnds] =
    serve(leader, at, Security.none)

  /** FrontEnd との接続を TLS にします。`security.containers` の証明書を使います。
    *
    * JADE の `BIFESDispatcher` は匿名の暗号方式を使いますが、今の Java はこれを無効にしています。 FrontEnd
    * の側では、証明書を確かめる `JICPSConnection` を使う接続の管理を指定します。
    */
  def serve(
      leader: Endpoint,
      at: Endpoint,
      security: Security
  )(using clock: Clock): Future[FrontEnds] =
    serving(leader, at, security, None)

  /** 権限を確かめるプラットフォームの FrontEnd を受け付けます。FrontEnd のコンテナーは `login` のユーザーのものになります。 */
  def serve(
      leader: Endpoint,
      at: Endpoint,
      security: Security,
      login: Login
  )(using clock: Clock): Future[FrontEnds] =
    serving(leader, at, security, Some(login))

  private def serving(
      leader: Endpoint,
      at: Endpoint,
      security: Security,
      login: Option[Login]
  )(using clock: Clock): Future[FrontEnds] =
    // 参加できない指定なら、FrontEnd を待たずに、ここで失敗にします
    security
      .joining(login)
      .fold(
        problem => Future.failed(IllegalArgumentException(problem)),
        bind(leader, at, security, _, login)
      )

  private def bind(
      leader: Endpoint,
      at: Endpoint,
      security: Security,
      joining: Security,
      login: Option[Login]
  )(using clock: Clock): Future[FrontEnds] = {
    val scope = scopes.open("jade-front-ends")
    val entries = PlatformEntries(scopes)
    FrontEndServer
      .bind(at, security)((asked, toFrontEnd) => {
        SplitJoining.join(entries, leader, asked, toFrontEnd, joining, login)
      })(using scope)
      .map(FrontEnds(_, scope))(using ExecutionContext.parasitic)
      // 受け付けられなければ、起動したものを残しません
      .andThen({ case Failure(_) => scope.close() })(using
        ExecutionContext.parasitic
      )
  }
}
