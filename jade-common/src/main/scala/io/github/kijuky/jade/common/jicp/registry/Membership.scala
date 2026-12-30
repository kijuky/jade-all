// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.registry

import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.JadeException
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.NodeService
import io.github.kijuky.jade.common.jicp.protocol.PlatformCommand
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.registry.Services
import io.github.kijuky.jade.common.jicp.replication.Recovery
import io.github.kijuky.jade.common.jicp.replication.Replicas
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.local.Registration
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.Guard

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** コンテナーの参加と離脱、サービスのロケーションの問い合わせを受けます。
  *
  * @param tell 1 つのコンテナーに、トピックの登録を通知します
  */
private[jade] final class Membership(
    platformName: PlatformName,
    self: NodeRef,
    registry: ContainerRegistry,
    monitor: NodeMonitor,
    recovery: Recovery,
    replicas: Replicas,
    routes: Routes,
    local: LocalAgents,
    guard: Option[Guard],
    tell: (NodeRef, Registration, Boolean) => Future[Unit]
)(using ExecutionContext) {

  def serve(command: Command): Future[Command] =
    (PlatformCommand.of(command.code), command.params) match {
      case (Some(PlatformCommand.GetPlatformName), _) =>
        Future.successful(Command.ok(Value.Text(platformName)))
      case (Some(PlatformCommand.AddReplica), Value.Text(manager) +: _) =>
        replicas
          .add(TransportAddress(manager))
          .map(_ => Command.ok(Value.Null))
      case (
            Some(PlatformCommand.AddNode),
            Value.NodeDescription(added, _, owner) +: rest
          ) =>
        guard.fold(join(added, rest.headOption))(found => {
          found
            .admit(owner)
            .fold(
              Future.successful(
                JadeException.unauthorised(
                  s"${added.name} is not authorised"
                )
              )
            )(user => {
              join(added, rest.headOption).map(reply => {
                reply.params.headOption.foreach({
                  case Value.Text(name) =>
                    found.joined(ContainerName(name), UserName(user))
                  case _ => ()
                })
                reply
              })(using ExecutionContext.parasitic)
            })
        })
      case (
            Some(PlatformCommand.FindAllSlices),
            Value.Text(NodeService.Topics.wire) +: _
          ) =>
        registry
          .read(self +: _.subscribers)
          .map(nodes => {
            val proxy = Services.proxyClass(NodeService.Topics.wire)
            Command.ok(Value.Many(nodes.map(Value.Slice(proxy, _))))
          })
      case (
            Some(PlatformCommand.RemoveNode),
            Value.NodeDescription(removed, _, _) +: _
          ) =>
        registry.removeNode(removed.id)
        Future.successful(Command.ok(Value.Null))
      case (
            Some(PlatformCommand.FindSlice),
            Seq(Value.Text(service), Value.Text(slice))
          ) =>
        findSlice(slice).map(found => {
          val proxy = Services.proxyClass(service)
          Command.ok(found.fold(Value.Null)(Value.Slice(proxy, _)))
        })
      case _ => Future.successful(Command.ok(Value.Null))
    }

  private def join(node: NodeRef, services: Option[Value]): Future[Command] = {
    val replica = Services.provides(services, NodeService.MainReplication)
    val topical = Services.provides(services, NodeService.Topics)
    // バックアップのメインコンテナーは同じ名前を名乗るので、番号を付けます
    val wanted =
      if (replica)
        node.copy(name =
          ContainerName(s"${ContainerName.Main}-${replicas.next()}")
        )
      else node
    registry
      .add(wanted)
      .flatMap(name => {
        local.publish(PlatformEvent.ContainerAdded(name))
        monitor.watch(name)
        recovery.save()
        val added = node.copy(name = name)
        // バックアップには、トピックの登録を受けるかどうかも通知します
        if (topical)
          registry.update(found => found.copy(topical = found.topical + name))
        if (replica) replicas.joined(added)
        replicas.added(added)
        routes
          .greet(added)
          .flatMap(_ => {
            if (topical) welcome(added) else Future.unit
          })
          .map(_ => Command.ok(Value.Text(name)))
      })
  }

  // 参加したコンテナーに、ここまでの登録を通知します
  private def welcome(node: NodeRef): Future[Unit] =
    Future
      .traverse(local.topics.all)(tell(node, _, true))
      .map(_ => ())
      .recover(error => {
        local.warn(s"cannot tell ${node.name} about topics: $error")
      })

  private def findSlice(slice: String): Future[Option[NodeRef]] =
    if (slice == Services.MainSlice || slice == ContainerName.Main)
      Future.successful(Some(self))
    else registry.read(_.containers.get(ContainerName(slice)))
}
