// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.member

import io.github.kijuky.jade.common.jicp.codec.RequestDecoder
import io.github.kijuky.jade.common.jicp.protocol.AgentRequest
import io.github.kijuky.jade.common.jicp.protocol.AgentState
import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.Dispatch
import io.github.kijuky.jade.common.jicp.protocol.HorizontalCommand
import io.github.kijuky.jade.common.jicp.protocol.JadeException
import io.github.kijuky.jade.common.jicp.protocol.MessagingRequest
import io.github.kijuky.jade.common.jicp.protocol.SecurityRequest
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.local.AgentControl
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.PermissionAction
import io.github.kijuky.jade.common.security.Access
import io.github.kijuky.jade.common.security.PermissionKind
import io.github.kijuky.jade.common.security.Policy

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** 参加したコンテナーが、ほかのコンテナーから受けるコマンドを処理します。
  *
  * @param report 状態が変わったことを、メインコンテナーに通知します
  */
private[jade] final class MemberCommands(
    policy: Option[Policy],
    local: LocalAgents,
    report: (Verb, AgentId) => Future[Unit]
)(using ExecutionContext) {

  def accept(command: Command): Future[Value] =
    Dispatch.serve(command, local)(serve)

  private def serve(command: HorizontalCommand): Future[Value] =
    RequestDecoder.decode(command) match {
      case AgentRequest.Kill(id) => control(id, _.kill(id.localName))
      case AgentRequest.ChangeState(id, AgentState.Suspended) =>
        control(id, _.suspend(id.localName)).flatMap(reported(_, id, true))
      case AgentRequest.ChangeState(id, AgentState.Active) =>
        control(id, _.resume(id.localName)).flatMap(reported(_, id, false))
      case AgentRequest.Create(id, className, arguments) =>
        local.control
          .flatMap(_.create(id.localName, className, arguments))
          .map(_ => Value.Null)
          .recover(error => {
            JadeException.notFound(s"cannot create ${id.name}: $error")
          })
      case AgentRequest.ExitContainer =>
        local.control.foreach(_.shutdown())
        Future.successful(Value.Null)
      case SecurityRequest.CheckAccess(words) =>
        Future.successful(Value.Flag(permitted(words)))
      case MessagingRequest.Notice => Future.successful(Value.Null)
      case _ => refuse(s"${command.service}/${command.name}")
    }

  private def permitted(words: Seq[String]): Boolean =
    words match {
      case user +: kind +: action +: targets =>
        val access =
          Access(
            PermissionKind.valueOf(kind),
            PermissionAction(action),
            targets.grouped(2).collect({ case Seq(k, v) => k -> v }).toSeq
          )
        policy.forall(_.allows(Option(user).filter(_.nonEmpty), access))
      case _ => false
    }

  private def reported(
      answer: Value,
      id: AgentId,
      suspended: Boolean
  ): Future[Value] = {
    val verb = if (suspended) Verb.AgentSuspended else Verb.AgentResumed
    if (answer != Value.Null) Future.successful(answer)
    else report(verb, id).map(_ => answer)
  }

  private def control(
      id: AgentId,
      change: AgentControl => Future[Boolean]
  ): Future[Value] =
    local.control
      .flatMap(change)
      .map(found => {
        if (found) Value.Null
        else JadeException.notFound(s"no agent ${id.name}")
      })

  private def refuse(command: String): Future[Value] = {
    local.warn(s"unsupported command: $command")
    Future.successful(JadeException.notFound(s"$command is not supported"))
  }
}
