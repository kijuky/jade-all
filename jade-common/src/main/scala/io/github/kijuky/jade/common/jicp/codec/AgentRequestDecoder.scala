// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.codec

import io.github.kijuky.jade.common.jicp.protocol.AgentRequest
import io.github.kijuky.jade.common.jicp.protocol.AgentState
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.model.ClassName

import scala.PartialFunction

/** エージェントの管理と移動のコマンドを読みます。 */
private[jade] object AgentRequestDecoder {

  def management(
      verb: Verb,
      params: Seq[Value]
  ): Option[AgentRequest] =
    PartialFunction.condOpt((verb, params)) {
      case (
            Verb.AgentBorn,
            Seq(Value.Agent(id), Value.Container(container), _*)
          ) =>
        AgentRequest.Born(id, container.name)
      case (Verb.AgentDead, Value.Agent(id) +: _)      => AgentRequest.Dead(id)
      case (Verb.AgentSuspended, Value.Agent(id) +: _) =>
        AgentRequest.Suspended(id)
      case (Verb.AgentResumed, Value.Agent(id) +: _) =>
        AgentRequest.Resumed(id)
      case (Verb.KillAgent, Value.Agent(id) +: _) => AgentRequest.Kill(id)
      case (
            Verb.ChangeAgentState,
            Seq(Value.Agent(id), Value.Number(AgentState.Suspended.code), _*)
          ) =>
        AgentRequest.ChangeState(id, AgentState.Suspended)
      case (
            Verb.ChangeAgentState,
            Seq(Value.Agent(id), Value.Number(AgentState.Active.code), _*)
          ) =>
        AgentRequest.ChangeState(id, AgentState.Active)
      case (
            Verb.CreateAgent,
            Value.Agent(id) +: Value.Text(className) +: rest
          ) =>
        val arguments = rest.headOption.fold(Nil)(Arguments.read)
        AgentRequest.Create(id, ClassName(className), arguments)
      case (Verb.ExitContainer, _) => AgentRequest.ExitContainer
    }

  def mobility(
      verb: Verb,
      params: Seq[Value]
  ): Option[AgentRequest] =
    PartialFunction.condOpt((verb, params)) {
      case (
            Verb.TransferIdentity,
            Seq(
              Value.Agent(id),
              Value.Container(from),
              Value.Container(to),
              _*
            )
          ) =>
        AgentRequest.Transfer(id, from.name, to.name)
      case (
            Verb.ClonedAgent,
            Value.Agent(id) +: Value.Container(container) +: _
          ) =>
        AgentRequest.Born(id, container.name)
    }
}
