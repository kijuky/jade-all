// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.protocol

import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.HorizontalCommand
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.local.Registration
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId

import scala.PartialFunction
import scala.concurrent.Future

/** ほかのコンテナーから届いた、トピックの登録と解除のコマンドです。 */
private[jade] object Subscription {

  def unapply(command: HorizontalCommand): Option[(Registration, Boolean)] =
    PartialFunction.condOpt(
      (Verb.of(command.service, command.name), command.params)
    ) {
      case (
            Some(verb @ (Verb.Register | Verb.Deregister)),
            Seq(Value.Agent(agent), Value.Agent(topic), _*)
          ) =>
        (Registration(agent, topic.localName), verb == Verb.Register)
    }
}

/** ほかのコンテナーから届いた、メッセージの配送のコマンドです。 */
private[jade] object Dispatch {

  def unapply(command: HorizontalCommand): Option[(Seq[AclMessage], AgentId)] =
    PartialFunction.condOpt(
      (Verb.of(command.service, command.name), command.params)
    ) {
      case (
            Some(Verb.DispatchLocally),
            Seq(_, Value.Message(message), Value.Agent(receiver), _*)
          ) =>
        (Seq(message), receiver)
      case (
            Some(Verb.DispatchLocally),
            Seq(_, Value.Messages(messages), Value.Agent(receiver), _*)
          ) =>
        (messages, receiver)
    }

  /** ノードへのコマンドを処理します。配送はこのコンテナーに配り、ほかのコマンドは `other` に渡します。 */
  def serve(command: Command, local: LocalAgents)(
      other: HorizontalCommand => Future[Value]
  ): Future[Value] =
    command.params.headOption match {
      case Some(Value.Horizontal(Dispatch(messages, receiver))) =>
        messages.foreach(deliver(local, _, receiver))
        Future.successful(Value.Null)
      case Some(Value.Horizontal(Subscription(registration, registered))) =>
        local.topics.change(registration, registered)
        Future.successful(Value.Null)
      case Some(Value.Horizontal(horizontal)) => other(horizontal)
      case _                                  => Future.successful(Value.Null)
    }

  private def deliver(
      local: LocalAgents,
      message: AclMessage,
      receiver: AgentId
  ): Unit = {
    if (!local.deliver(message, receiver))
      local.undeliverable(message, receiver, "not here")
  }
}
