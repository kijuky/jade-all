// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.registry

import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.jicp.registry.Services
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.Access

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** 参加しているコンテナーの方針で、してよいかを尋ねます。 */
private[jade] final class ContainerPermissions(
    registry: ContainerRegistry,
    transport: JicpLink
)(using ExecutionContext) {

  def permits(
      container: ContainerName,
      user: Option[UserName],
      access: Access
  ): Future[Boolean] =
    // メインコンテナーには、全体の方針のほかの方針はありません
    if (container == ContainerName.Main) Future.successful(true)
    else {
      val targets = access.targets.flatMap((key, value) => Seq(key, value))
      val params =
        Seq(user.getOrElse(""), access.kind.toString, access.action) ++ targets
      registry.withNode(container)(node => {
        val command =
          Services.horizontal(
            node.id,
            Verb.CheckAccess,
            params.map(Value.Text.apply)*
          )
        transport
          .callAll(node, command)
          .map(
            _.exists(_.params.headOption.contains(Value.Flag(true)))
          )
      })
    }
}
