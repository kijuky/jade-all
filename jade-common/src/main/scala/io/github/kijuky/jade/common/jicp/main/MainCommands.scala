// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.main

import io.github.kijuky.jade.common.jicp.codec.RequestDecoder
import io.github.kijuky.jade.common.jicp.member.LocalNode
import io.github.kijuky.jade.common.jicp.protocol.AgentRequest
import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.Dispatch
import io.github.kijuky.jade.common.jicp.protocol.HorizontalCommand
import io.github.kijuky.jade.common.jicp.protocol.JadeException
import io.github.kijuky.jade.common.jicp.protocol.MessagingRequest
import io.github.kijuky.jade.common.jicp.protocol.ReplicationRequest
import io.github.kijuky.jade.common.jicp.protocol.SecurityRequest
import io.github.kijuky.jade.common.jicp.protocol.UnsupportedRequest
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.registry.Membership
import io.github.kijuky.jade.common.jicp.replication.Replicas
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.model.NodeId

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** メインコンテナーに届くコマンドを、受け持ちに振り分けます。 */
private[jade] final class MainCommands(
    node: LocalNode,
    local: LocalAgents,
    replicas: Replicas,
    membership: Membership,
    agentRequests: AgentRequests,
    messagingRequests: MessagingRequests,
    securityRequests: SecurityRequests
)(using ExecutionContext) {

  def handle(command: Command): Future[Command] =
    if (command.objectId == NodeId.Platform) membership.serve(command)
    else
      node
        .ping(command)
        .getOrElse(Dispatch.serve(command, local)(serve).map(Command.ok))

  private def serve(command: HorizontalCommand): Future[Value] =
    (RequestDecoder.decode(command) match {
      case request: AgentRequest     => agentRequests.serve(request)
      case request: MessagingRequest => Some(messagingRequests.serve(request))
      case request: SecurityRequest  => securityRequests.serve(request)
      case found: ReplicationRequest => Some(replicas.serve(found))
      case UnsupportedRequest(_)     => None
    }).getOrElse(refuse(command))

  private def refuse(command: HorizontalCommand): Future[Value] = {
    val label = s"${command.service}/${command.name}"
    local.warn(s"unsupported command: $label")
    Future.successful(JadeException.notFound(s"$label is not supported"))
  }
}
