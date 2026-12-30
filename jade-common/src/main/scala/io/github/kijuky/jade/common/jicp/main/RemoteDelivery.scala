// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.main

import io.github.kijuky.jade.common.delivery.Outboxes
import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.registry.ContainerRegistry
import io.github.kijuky.jade.common.jicp.registry.Services
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.security.Guard

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** メインコンテナーから、ほかのコンテナーのエージェントへ配送します。 */
private[jade] final class RemoteDelivery(
    registry: ContainerRegistry,
    transport: JicpLink,
    outboxes: Outboxes,
    local: LocalAgents,
    guard: Option[Guard]
)(using ExecutionContext) {

  def send(message: AclMessage, receiver: AgentId): Unit = {
    outboxes.execute(
      receiver.name,
      local.undeliverable(message, receiver, _)
    )(() => {
      attempt(message, receiver)
        // 移った直後はロケーションが古いことがあるので、引き直してもう一度送ります
        .flatMap(problem => {
          if (problem.isEmpty) Future.successful(problem)
          else attempt(message, receiver)
        })
        .map(_.foreach(local.undeliverable(message, receiver, _)))
        .recover(error => {
          local.undeliverable(message, receiver, s"cannot send: $error")
        })
    })
  }

  // 届けられなければ、理由を返します
  private def attempt(
      message: AclMessage,
      receiver: AgentId
  ): Future[Option[String]] =
    registry
      .read(_.nodeOf(receiver.localName))
      .flatMap(
        _.fold(Future.successful(Option("not found")))(
          dispatch(_, message, receiver)
        )
      )

  private def dispatch(
      target: NodeRef,
      message: AclMessage,
      receiver: AgentId
  ): Future[Option[String]] = {
    val plain = Services.dispatch(target.id, message, receiver)
    // 権限を確かめるプラットフォームでは、送信者の所有者を添えます
    val command =
      message.sender
        .flatMap(sender => {
          guard
            .flatMap(found => {
              found.requester(Some(sender))
            })
            .map(Services.sentBy(plain, sender.name, _))
        })
        .getOrElse(plain)
    transport
      .callAll(target, command)
      .map(replies => Option.when(replies.exists(_.refused))("refused"))
  }
}
