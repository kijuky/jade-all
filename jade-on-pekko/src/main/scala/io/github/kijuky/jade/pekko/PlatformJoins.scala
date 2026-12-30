package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.local.AgentControl
import io.github.kijuky.jade.common.security.Login
import io.github.kijuky.jade.pekko.assembly.PlatformAssembly
import io.github.kijuky.jade.pekko.assembly.Scopes

import java.time.Clock
import scala.concurrent.Future

/** [[PekkoPlatform]] の、JADE のメインコンテナーに参加するエントリーポイントです。 */
trait PlatformJoins {

  private[pekko] def scopes: Scopes

  /** ポートは空いているものを使い、127.0.0.1 で待ち受けます。 */
  def join(leader: Endpoint)(using clock: Clock): Future[PekkoPlatform] =
    join(leader, Endpoint.loopback(Port.Any), Port.Any)

  /** JADE のメインコンテナーに参加します。
    *
    * @param leader メインコンテナーの接続先です
    * @param local このコンテナーがコマンドを受ける待ち受けです
    * @param httpPort ほかのプラットフォームと送受信する、HTTP の MTP のポートです
    * @param clock 送るメッセージの日時に使う時計です
    */
  def join(
      leader: Endpoint,
      local: Endpoint,
      httpPort: Port
  )(using clock: Clock): Future[PekkoPlatform] =
    PlatformAssembly.joining(
      scopes,
      leader,
      local,
      httpPort,
      Security.none,
      identity,
      None
    )

  /** 通信を暗号化して参加します。 */
  def join(
      leader: Endpoint,
      local: Endpoint,
      httpPort: Port,
      security: Security
  )(using clock: Clock): Future[PekkoPlatform] =
    PlatformAssembly.joining(
      scopes,
      leader,
      local,
      httpPort,
      security,
      identity,
      None
    )

  /** 権限を確かめるプラットフォームに参加します。 */
  def join(
      leader: Endpoint,
      local: Endpoint,
      httpPort: Port,
      security: Security,
      login: Login
  )(using clock: Clock): Future[PekkoPlatform] =
    PlatformAssembly.joining(
      scopes,
      leader,
      local,
      httpPort,
      security,
      identity,
      Some(login)
    )

  /** コマンドの受け方を `forward` で変えて参加します。 */
  private[pekko] def join(
      leader: Endpoint,
      security: Security,
      forward: AgentControl => AgentControl,
      login: Option[Login]
  )(using clock: Clock): Future[PekkoPlatform] =
    PlatformAssembly.joining(
      scopes,
      leader,
      Endpoint.loopback(Port.Any),
      Port.Any,
      security,
      forward,
      login
    )
}
