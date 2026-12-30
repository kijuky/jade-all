// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.member

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.delivery.Outboxes
import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.jicp.registry.Services
import io.github.kijuky.jade.common.local.IntraPlatform
import io.github.kijuky.jade.common.local.Registration
import io.github.kijuky.jade.common.model.Topic
import io.github.kijuky.jade.common.runtime.Engine

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** JICP で、ほかのコンテナーと通信するコンテナーの共通部分です。 */
private[jade] abstract class JicpContainer(
    protected val transport: JicpLink,
    protected val node: LocalNode
)(using engine: Engine)
    extends IntraPlatform {
  protected given ExecutionContext = engine.executionContext

  protected val outboxes: Outboxes = Outboxes(engine)

  override def port: Port =
    transport.address.port

  /** 1 つのコンテナーに、トピックの登録か解除を通知します。 */
  protected def tellTopic(
      target: NodeRef,
      registration: Registration,
      registered: Boolean
  ): Future[Unit] = {
    val command =
      Services.horizontal(
        target.id,
        if (registered) Verb.Register else Verb.Deregister,
        Value.Agent(registration.agent),
        Value.Agent(Topic(registration.topic))
      )
    transport
      .callAll(target, command)
      .map(_ => ())
  }
}
