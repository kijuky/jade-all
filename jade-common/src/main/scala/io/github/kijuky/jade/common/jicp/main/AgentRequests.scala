// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.main

import io.github.kijuky.jade.common.jicp.protocol.AgentRequest
import io.github.kijuky.jade.common.jicp.protocol.JadeException
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.security.Guard

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** メインコンテナーが受ける、エージェントの増減と移動のコマンドです。 */
private[jade] final class AgentRequests(
    local: LocalAgents,
    directory: PlatformDirectory,
    mobility: Mobility,
    guard: Option[Guard]
)(using ExecutionContext) {

  def serve(request: AgentRequest): Option[Future[Value]] =
    request match {
      case AgentRequest.Born(id, container) =>
        Some(
          if (!guard.forall(_.born(id.localName, container))) {
            Future.successful(
              JadeException.security(s"not authorised to create ${id.name}")
            )
          } else {
            directory
              .born(id, container, Origin.Elsewhere)
              .map(claimed => {
                if (claimed) Value.Null
                else JadeException.nameClash(LocalName(id.name))
              })
          }
        )
      case AgentRequest.Dead(id) =>
        directory.dead(id, Origin.Elsewhere)
        done
      case AgentRequest.Suspended(id) =>
        local.publish(PlatformEvent.AgentSuspended(id.localName))
        done
      case AgentRequest.Resumed(id) =>
        local.publish(PlatformEvent.AgentResumed(id.localName))
        done
      case AgentRequest.Transfer(id, from, to) =>
        Some(mobility.transfer(id, from, to))
      // メインコンテナーが受けるコマンドではありません
      case AgentRequest.Kill(_) | AgentRequest.ChangeState(_, _) |
          AgentRequest.Create(_, _, _) | AgentRequest.ExitContainer =>
        None
    }

  private def done: Option[Future[Value]] =
    Some(Future.successful(Value.Null))
}
