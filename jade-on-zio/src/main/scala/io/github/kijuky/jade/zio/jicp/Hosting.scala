package io.github.kijuky.jade.zio.jicp

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.jicp.main.MainContainer
import io.github.kijuky.jade.common.jicp.replication.Follower
import io.github.kijuky.jade.common.jicp.replication.Snapshot
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.security.Guard
import io.github.kijuky.jade.zio.Assembly
import io.github.kijuky.jade.zio.ZioPlatform
import io.github.kijuky.jade.zio.ZioStandby
import zio.Promise
import zio.Scope
import zio.ZIO

/** JADE のコンテナーが参加できる、メインコンテナーを組み立てます。メインコンテナーの手続きは jade-on-pekko と共有します。 */
private[zio] object Hosting {

  def main(
      name: PlatformName,
      containers: Endpoint,
      http: Endpoint,
      security: Security,
      guard: Option[Guard]
  ): ZIO[Scope, Throwable, ZioPlatform] =
    for {
      _ <-
        ZIO.foreachDiscard(guard)(found => {
          ZIO.attemptBlocking(found.start(security))
        })
      hosted <- host(name, containers, http, security, guard, None)
    } yield hosted.head

  /** `leader` を監視し、応答しなくなると、最後にコピーした状態でメインコンテナーになります。 */
  def standby(
      leader: Endpoint,
      containers: Endpoint,
      http: Endpoint,
      security: Security
  ): ZIO[Scope, Throwable, ZioStandby] =
    for {
      engine <- ZioEngine.make
      opened <-
        JicpSockets.open(Endpoint(containers.host, Port.Any), security, engine)
      watching <-
        ZIO.fromFuture(_ => Follower.watch(leader, opened.last)(using engine))
      // 引き継いだ後も、JADE のバックアップはこのノードを監視するので、メインコンテナーを閉じてから終了します
      _ <- ZIO.addFinalizer(ZIO.fromFuture(_ => watching.leave()).ignore)
      taken <- Promise.make[Throwable, ZioPlatform]
      _ <-
        ZIO
          .fromFuture(_ => watching.lost)
          .flatMap(snapshot => promote(snapshot, containers, http, security))
          .intoPromise(taken)
          .forkScoped
    } yield ZioStandby(taken)

  // DF の登録は、JADE のレプリケーションと同じく引き継ぎません
  private def promote(
      snapshot: Snapshot,
      containers: Endpoint,
      http: Endpoint,
      security: Security
  ): ZIO[Scope, Throwable, ZioPlatform] =
    for {
      hosted <-
        host(
          snapshot.platformName,
          containers,
          http,
          security,
          None,
          Some(snapshot.survivors)
        )
      _ <- ZIO.fromFuture(_ => hosted.last.takeOver())
    } yield hosted.head

  private def host(
      name: PlatformName,
      containers: Endpoint,
      http: Endpoint,
      security: Security,
      guard: Option[Guard],
      restored: Option[Snapshot]
  ): ZIO[Scope, Throwable, (ZioPlatform, MainContainer)] =
    for {
      wiring <- Wiring.make(containers, http, security)
      main <-
        ZIO.fromFuture(_ => {
          MainContainer.start(
            name,
            containers.host,
            wiring.bind,
            wiring.agents(identity),
            restored,
            guard
          )(using wiring.engine)
        })
      _ <- ZIO.addFinalizer(ZIO.fromFuture(_ => main.close()).ignore)
      platform <- wiring.assemble(name, main)
      _ <- Assembly.services(platform, containers.host, guard, wiring.engine)
    } yield (platform, main)
}
