package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.jicp.frontend.BackEnd
import io.github.kijuky.jade.common.jicp.frontend.FrontCommand
import io.github.kijuky.jade.common.jicp.frontend.FrontEndReplies
import io.github.kijuky.jade.common.jicp.frontend.FrontEndSessions
import io.github.kijuky.jade.common.jicp.frontend.SplitContainer
import io.github.kijuky.jade.common.security.Login
import io.github.kijuky.jade.zio.frontend.FrontEndSockets
import io.github.kijuky.jade.zio.frontend.ZioSplitMember
import io.github.kijuky.jade.zio.jicp.Joining
import io.github.kijuky.jade.zio.jicp.Listener
import io.github.kijuky.jade.zio.jicp.ZioEngine
import zio.Exit
import zio.Scope
import zio.Task
import zio.ZEnvironment
import zio.ZIO

import scala.concurrent.Promise

/** JADE の分割コンテナー（`jade.MicroBoot` など）の FrontEnd を受け付けるエンドポイントです。[[ZioFrontEnds.serve]] で作ります。
  *
  * FrontEnd の `-host` と `-port` には、このエンドポイントを指定します。つないできた FrontEnd それぞれに、その代わりをする ZIO のコンテナーを
  * 1 つ作り、メインコンテナーに参加させます。切れた接続は、FrontEnd の指定する時間まで再接続を待ち、来なければコンテナーを閉じます。
  */
final class ZioFrontEnds private (val port: Port)

object ZioFrontEnds {

  /** `leader` のメインコンテナーに参加する FrontEnd を、`at` で受け付けます。`Scope` を閉じると、受け付けをやめます。 */
  def serve(
      leader: Endpoint,
      at: Endpoint
  ): ZIO[Scope, Throwable, ZioFrontEnds] =
    serving(leader, at, Security.none, None)

  /** `security.containers` があれば、FrontEnd との接続を、その証明書で TLS にします。 */
  def serve(
      leader: Endpoint,
      at: Endpoint,
      security: Security
  ): ZIO[Scope, Throwable, ZioFrontEnds] =
    serving(leader, at, security, None)

  /** JADE-S のメインコンテナーに、`login` のユーザーとして参加させます。FrontEnd のエージェントは、そのユーザーの権限で動きます。 */
  def serve(
      leader: Endpoint,
      at: Endpoint,
      security: Security,
      login: Login
  ): ZIO[Scope, Throwable, ZioFrontEnds] =
    serving(leader, at, security, Some(login))

  private def serving(
      leader: Endpoint,
      at: Endpoint,
      security: Security,
      login: Option[Login]
  ): ZIO[Scope, Throwable, ZioFrontEnds] =
    for {
      joining <-
        ZIO.fromEither(security.joining(login)).mapError(
          IllegalArgumentException(_)
        )
      engine <- ZioEngine.make
      sessions =
        FrontEndSessions(
          at.host,
          (asked, toFrontEnd) => {
            engine.future(
              split(leader, at, asked, toFrontEnd, joining, login, engine)
            )
          }
        )(using engine)
      listener <- Listener.open(at, security)
      _ <- ZIO.addFinalizer(ZIO.succeed(sessions.endAll()))
      sockets =
        FrontEndSockets(FrontEndReplies(at.host, sessions)(using engine))
      connections <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
      _ <-
        sockets
          .accept(listener)
          .provideEnvironment(ZEnvironment(connections))
          .forkScoped
    } yield ZioFrontEnds(listener.port)

  // FrontEnd ごとの Scope で参加して、BackEnd を閉じると、その Scope を閉じます
  private def split(
      leader: Endpoint,
      at: Endpoint,
      asked: Map[String, String],
      toFrontEnd: FrontCommand => Unit,
      security: Security,
      login: Option[Login],
      engine: ZioEngine
  ): Task[BackEnd] = {
    val made = Promise[SplitContainer]()
    val local = Endpoint(at.host, Port.Any)
    Scope.make.flatMap(scope => {
      Joining
        .join(
          leader,
          local,
          local,
          security,
          login,
          SplitContainer.forwardTo(made.future)
        )
        .provideEnvironment(ZEnvironment(scope))
        .flatMap(platform => {
          ZIO.fromFuture(_ => {
            SplitContainer.welcome(
              ZioSplitMember(platform, scope, engine),
              asked,
              toFrontEnd
            )
          })
        })
        .tapBoth(
          _ => scope.close(Exit.unit),
          container => ZIO.succeed(made.success(container))
        )
    })
  }
}
