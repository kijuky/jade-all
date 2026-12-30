// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.member

import io.github.kijuky.jade.common.delivery.Outboxes
import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.NodeService
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.jicp.registry.Services
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.security.Login

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** 参加したコンテナーから、ほかのコンテナーのエージェントへ配送します。 */
private[jade] final class MemberDelivery(
    link: MainLink,
    transport: JicpLink,
    outboxes: Outboxes,
    local: LocalAgents,
    login: Option[Login]
)(using ExecutionContext) {

  def send(message: AclMessage, receiver: AgentId): Unit = {
    outboxes.execute(
      receiver.name,
      local.undeliverable(message, receiver, _)
    )(() => {
      dispatch(message, receiver).recover(error => {
        local.undeliverable(message, receiver, s"cannot send: $error")
      })
    })
  }

  private def dispatch(
      message: AclMessage,
      receiver: AgentId
  ): Future[Unit] =
    link
      .call(
        Verb.GetAgentLocation,
        Value.Agent(receiver)
      )
      .flatMap {
        case Value.Container(found) =>
          link
            .slice(NodeService.Messaging, found.name)
            .flatMap(deliver(_, message, receiver))
        case _ =>
          local.undeliverable(message, receiver, "not found")
          Future.unit
      }

  private def deliver(
      target: NodeRef,
      message: AclMessage,
      receiver: AgentId
  ): Future[Unit] = {
    val plain = Services.dispatch(target.id, message, receiver)
    // このコンテナーのエージェントは、参加したユーザーのものです
    val command =
      login
        .zip(message.sender)
        .fold(plain)((found, sender) => {
          Services.sentBy(plain, sender.name, found.credentials.user)
        })
    transport
      .call(link.address(target), command)
      .map(reply => require(!reply.refused, "refused"))
  }
}
