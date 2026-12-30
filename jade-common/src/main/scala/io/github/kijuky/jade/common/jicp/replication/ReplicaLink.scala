// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.replication

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.PlatformCommand
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.jicp.registry.Services
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.model.NodeId

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** バックアップへの送信です。届かなくても、こちらは続けて動くので、警告だけを残します。 */
private[jade] final class ReplicaLink(
    transport: JicpLink,
    local: LocalAgents
)(using ExecutionContext) {

  def send(
      node: NodeRef,
      verb: Verb,
      params: Value*
  ): Future[Unit] = {
    val command =
      Services.horizontal(node.id, verb, params*)
    transport
      .callAll(node, command)
      .map(_ => ())
      .recover(error => {
        local.warn(s"cannot update the replica ${node.name}: $error")
      })
  }

  def call(
      address: Endpoint,
      code: PlatformCommand,
      params: Value*
  ): Future[Unit] =
    transport
      .call(address, Command(code.code, NodeId.Platform, params))
      .map(_ => ())
      .recover(error => {
        local.warn(s"cannot update the replica at $address: $error")
      })
}
