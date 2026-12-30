package io.github.kijuky.jade.zio.jicp

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.jicp.member.MemberJoining
import io.github.kijuky.jade.common.local.AgentControl
import io.github.kijuky.jade.common.security.Login
import io.github.kijuky.jade.zio.ZioPlatform
import zio.Scope
import zio.ZIO

/** JADE のメインコンテナーに参加するコンテナーを組み立てます。参加の手続きは jade-on-pekko と共有します。 */
private[zio] object Joining {

  def join(
      leader: Endpoint,
      local: Endpoint,
      http: Endpoint,
      security: Security,
      login: Option[Login],
      adjust: AgentControl => AgentControl
  ): ZIO[Scope, Throwable, ZioPlatform] =
    for {
      wiring <- Wiring.make(local, http, security)
      member <-
        ZIO.fromFuture(_ => {
          MemberJoining.join(
            leader,
            wiring.link.address,
            wiring.agents(adjust),
            login,
            wiring.bind
          )(using wiring.engine)
        })
      _ <- ZIO.addFinalizer(ZIO.fromFuture(_ => member.close()).ignore)
      platform <- wiring.assemble(member.platformName, member)
    } yield platform
}
