// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.registry

import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.protocol.AgentState
import io.github.kijuky.jade.common.jicp.protocol.ContainerId
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.jicp.registry.Services
import io.github.kijuky.jade.common.local.ContainerAdmin
import io.github.kijuky.jade.common.local.Observation
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.runtime.Engine
import io.github.kijuky.jade.common.security.Access
import scodec.bits.ByteVector

import java.io.ByteArrayOutputStream
import java.io.ObjectOutputStream
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Using

/** 参加しているコンテナーに、JADE と同じコマンドを送ります。 */
private[jade] final class MemberAdmin(
    registry: ContainerRegistry,
    transport: JicpLink,
    host: Host
)(using engine: Engine)
    extends ContainerAdmin {
  private given ExecutionContext = engine.executionContext

  private val permissions = ContainerPermissions(registry, transport)

  override def containers: Future[Seq[ContainerId]] =
    registry.read(found => {
      val members =
        found.containers.toSeq
          .sortBy({ case (name, _) => name })
          .map({ case (name, node) => containerId(name, node) })
      ContainerId(ContainerName.Main, host) +: members
    })

  override def agentsOn(
      container: ContainerName
  ): Future[Option[Seq[LocalName]]] =
    registry.read(found => {
      val known =
        container == ContainerName.Main ||
          found.containers.contains(container)
      Option.when(known)(
        found.locations.values
          .filter(_.container == container)
          .map(_.agent)
          .toSeq
      )
    })

  override def containerOf(localName: LocalName): Future[Option[ContainerId]] =
    containers.flatMap(all => {
      registry
        .read(_.location(localName))
        .map(location => all.find(id => location.contains(id.name)))
    })

  override def create(
      container: ContainerName,
      id: AgentId,
      className: ClassName,
      arguments: Seq[String]
  ): Future[Boolean] =
    // 所有者と認証情報は使いません。最後は、すぐに起動するかどうかです
    send(
      container,
      Verb.CreateAgent,
      Value.Agent(id),
      Value.Text(className),
      array(arguments),
      Value.Null,
      Value.Null,
      Value.Flag(true)
    )

  override def kill(id: AgentId): Future[Boolean] =
    sendTo(id, Verb.KillAgent, Value.Agent(id))

  override def permits(
      container: ContainerName,
      user: Option[UserName],
      access: Access
  ): Future[Boolean] =
    permissions.permits(container, user, access)

  override def suspend(id: AgentId): Future[Boolean] =
    changeState(id, AgentState.Suspended)

  override def resume(id: AgentId): Future[Boolean] =
    changeState(id, AgentState.Active)

  override def exit(container: ContainerName): Future[Boolean] =
    // 終了するコンテナーは、応答を返す前に接続を閉じることがあります
    send(container, Verb.ExitContainer)
      .recover(_ => true)

  override def installMtp(
      container: ContainerName,
      address: TransportAddress,
      className: ClassName
  ): Future[Boolean] =
    send(
      container,
      Verb.InstallMtp,
      Value.Text(address),
      Value.Text(className)
    )

  override def uninstallMtp(
      container: ContainerName,
      address: TransportAddress
  ): Future[Boolean] =
    send(
      container,
      Verb.UninstallMtp,
      Value.Text(address)
    )

  override def move(id: AgentId, to: ContainerName): Future[Boolean] =
    mobility(id, to, Verb.MoveAgent)

  override def copy(
      id: AgentId,
      to: ContainerName,
      newName: LocalName
  ): Future[Boolean] =
    mobility(id, to, Verb.CopyAgent, Value.Text(newName))

  // 移し先が無ければ、エージェントが居るコンテナーに送りません
  private def mobility(
      id: AgentId,
      to: ContainerName,
      verb: Verb,
      rest: Value*
  ): Future[Boolean] =
    registry
      .read(found => (found.location(id.localName), found.containers.get(to)))
      .flatMap({
        case (Some(from), Some(_)) =>
          val where = Value.Container(ContainerId(to, host))
          val params = Seq(Value.Agent(id), where) ++ rest
          send(ContainerName(from), verb, params*)
        case _ => Future.successful(false)
      })

  override def observe(
      container: ContainerName,
      kind: Observation,
      tool: AgentId,
      target: AgentId,
      on: Boolean
  ): Future[Boolean] = {
    val verb =
      kind match {
        case Observation.Sniff =>
          if (on) Verb.SniffOn else Verb.SniffOff
        case Observation.Debug =>
          if (on) Verb.DebugOn else Verb.DebugOff
      }
    send(
      container,
      verb,
      Value.Agent(tool),
      Value.Agent(target)
    )
  }

  private def changeState(id: AgentId, state: AgentState): Future[Boolean] =
    sendTo(id, Verb.ChangeAgentState, Value.Agent(id), Value.Number(state.code))

  // エージェントが居るコンテナーに送ります
  private def sendTo(
      id: AgentId,
      verb: Verb,
      params: Value*
  ): Future[Boolean] =
    registry
      .read(_.location(id.localName))
      .flatMap(
        _.fold(Future.successful(false))(
          send(_, verb, params*)
        )
      )

  private def send(
      container: ContainerName,
      verb: Verb,
      params: Value*
  ): Future[Boolean] =
    registry.withNode(container)(node => {
      val command = Services.horizontal(node.id, verb, params*)
      transport
        .callAll(node, command)
        .map(_.forall(!_.refused))
    })

  private def containerId(name: ContainerName, node: NodeRef): ContainerId =
    ContainerId(
      ContainerName(name),
      node.addresses.headOption.fold(host)(_.host)
    )

  // create-agent の引数は、文字列の `Object[]` を Java でシリアライズした形です
  private def array(items: Seq[String]): Value = {
    val bytes = ByteArrayOutputStream()
    Using.resource(ObjectOutputStream(bytes))(
      _.writeObject(items.toArray[AnyRef])
    )
    Value.Serialized(ByteVector.view(bytes.toByteArray))
  }
}
