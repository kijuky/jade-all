// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.main

import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.jicp.registry.ContainerRegistry
import io.github.kijuky.jade.common.jicp.registry.Services
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.runtime.Engine

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** JADE のコンテナーが、エージェントを移すときの、メインコンテナーの役割です。
  *
  * 移動元がエージェントを移動先に作った後で、身元の引き渡しを頼んできます。
  */
private[jade] final class Mobility(
    registry: ContainerRegistry,
    transport: JicpLink,
    local: LocalAgents
)(using engine: Engine) {
  private given ExecutionContext = engine.executionContext

  /** 両方のコンテナーの準備ができれば、ロケーションを移して `true` を返します。 */
  def transfer(
      id: AgentId,
      from: ContainerName,
      to: ContainerName
  ): Future[Value] =
    Future
      .traverse(Seq(from, to))(prepare)
      .flatMap(ready => {
        if (ready.forall(identity)) registry.move(id.localName, to)
        else Future.successful(false)
      })
      .map(moved => {
        if (moved) {
          local.publish(PlatformEvent.AgentMoved(id.localName, to))
        }
        Value.Flag(moved)
      })

  private def prepare(container: ContainerName): Future[Boolean] =
    registry.withNode(container)(node => {
      val command =
        Services.horizontal(node.id, Verb.Prepare)
      transport
        .callAll(node, command)
        .map(_.forall(_.params.headOption.contains(Value.Flag(true))))
    })
      .recover(error => {
        local.warn(s"cannot prepare $container: $error")
        false
      })
}
