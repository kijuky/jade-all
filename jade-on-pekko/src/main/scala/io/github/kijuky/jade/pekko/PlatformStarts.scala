package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.security.Guard
import io.github.kijuky.jade.common.security.Realm
import io.github.kijuky.jade.pekko.assembly.PlatformAssembly
import io.github.kijuky.jade.pekko.assembly.Scopes

import java.time.Clock
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** [[PekkoPlatform]] の、コンテナーを作るエントリーポイントです。 */
trait PlatformStarts {

  private[pekko] def scopes: Scopes

  /** 待ち受けは 127.0.0.1 で、DF の検索は 100 件までです。 */
  def start(name: PlatformName, port: Port)(using
      clock: Clock
  ): Future[PekkoPlatform] =
    start(name, Endpoint.loopback(port), 100)

  /** 1 つのコンテナーだけのプラットフォームです。
    *
    * @param http HTTP の MTP の待ち受けです。ポートが [[Port.Any]] なら、空いているポートを使います
    * @param maxSearchResults DF が 1 回の検索で返す件数の上限です
    * @param clock 登録の期限の判定と、送るメッセージの日時に使う時計です
    */
  def start(name: PlatformName, http: Endpoint, maxSearchResults: Int)(using
      clock: Clock
  ): Future[PekkoPlatform] =
    PlatformAssembly.standalone(
      scopes,
      name,
      http,
      maxSearchResults,
      Security.none
    )

  /** 通信を暗号化します。
    *
    * @param security 暗号化と、相手の確認の設定です
    */
  def start(
      name: PlatformName,
      http: Endpoint,
      maxSearchResults: Int,
      security: Security
  )(using clock: Clock): Future[PekkoPlatform] =
    PlatformAssembly.standalone(scopes, name, http, maxSearchResults, security)

  /** HTTP の MTP は空いているポートで、待ち受けは 127.0.0.1、DF の検索は 100 件までです。 */
  def main(name: PlatformName, port: Port)(using
      clock: Clock
  ): Future[PekkoPlatform] =
    main(name, Endpoint.loopback(port), Port.Any, 100)

  /** JADE のコンテナーが参加できるメインコンテナーです。HTTP の MTP も持ちます。
    *
    * @param containers コンテナーが参加する待ち受けです
    * @param httpPort HTTP の MTP のポートです
    * @param maxSearchResults DF が 1 回の検索で返す件数の上限です
    * @param clock 登録の期限の判定と、送るメッセージの日時に使う時計です
    */
  def main(
      name: PlatformName,
      containers: Endpoint,
      httpPort: Port,
      maxSearchResults: Int
  )(using clock: Clock): Future[PekkoPlatform] =
    PlatformAssembly.hosting(
      scopes,
      name,
      containers,
      httpPort,
      maxSearchResults,
      Security.none,
      None,
      None
    )

  /** ユーザーを確かめて、権限を確かめるメインコンテナーです。 */
  def main(
      name: PlatformName,
      containers: Endpoint,
      httpPort: Port,
      maxSearchResults: Int,
      security: Security,
      realm: Realm
  )(using clock: Clock): Future[PekkoPlatform] = {
    val guard = Guard(name, realm)
    Future(guard.start(security))(using ExecutionContext.global).flatMap(_ => {
      PlatformAssembly.hosting(
        scopes,
        name,
        containers,
        httpPort,
        maxSearchResults,
        security,
        None,
        Some(guard)
      )
    })(using ExecutionContext.parasitic)
  }

  /** 通信を暗号化したメインコンテナーです。 */
  def main(
      name: PlatformName,
      containers: Endpoint,
      httpPort: Port,
      maxSearchResults: Int,
      security: Security
  )(using clock: Clock): Future[PekkoPlatform] =
    PlatformAssembly.hosting(
      scopes,
      name,
      containers,
      httpPort,
      maxSearchResults,
      security,
      None,
      None
    )

  /** HTTP の MTP は空いているポートで、待ち受けは 127.0.0.1、DF の検索は 100 件までです。 */
  def standby(leader: Endpoint, port: Port)(using
      clock: Clock
  ): Future[Standby] =
    standby(leader, Endpoint.loopback(port), Security.none)

  /** バックアップのメインコンテナーです。
    *
    * `leader` のメインコンテナーが応答しなくなると、`local` でメインコンテナーになって、参加していたコンテナーを引き継ぎます。
    * メインコンテナーは、JADE と Pekko のどちらでもかまいません。引き継ぐのは、コンテナー、エージェントのロケーション、MTP、トピックです。
    * JADE のレプリケーションと同じく、DF の登録は引き継ぎません。
    */
  def standby(leader: Endpoint, local: Endpoint, security: Security)(using
      clock: Clock
  ): Future[Standby] =
    Standby.watch(scopes, leader, local.host, security)(state => {
      PlatformAssembly.hosting(
        scopes,
        state.platformName,
        local,
        Port.Any,
        100,
        security,
        Some(state.survivors),
        None
      ).flatMap(platform => {
        platform.intra
          .fold(Future.unit)(_.takeOver())
          .map(_ => platform)(using ExecutionContext.parasitic)
      })(using ExecutionContext.parasitic)
    })
}
