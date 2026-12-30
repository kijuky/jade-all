// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.replication

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.jicp.protocol.ContainerId
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.PlatformCommand
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.jicp.registry.ContainerRegistry
import io.github.kijuky.jade.common.jicp.registry.Services
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.PlatformName

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** バックアップに、今の状態を通知します。
  *
  * @param nodes バックアップのノードです
  */
private[jade] final class ReplicaBriefing(
    platformName: PlatformName,
    host: Host,
    registry: ContainerRegistry,
    link: ReplicaLink,
    nodes: () => Seq[NodeRef]
)(using ExecutionContext) {

  // バックアップに、動いているエージェントとロケーションを通知します
  def fill(name: ContainerName): Future[Unit] =
    registry
      .read(found => (found.locations.values.toSeq, found.routes))
      .flatMap((locations, routes) => {
        // バックアップが名乗った名前で、後から参加したコンテナーと区別します
        val found = nodes().find(_.name == name)
        found
          .foreach(node => {
            routes.foreach((descriptor, container) => {
              link.send(
                node,
                Verb.MtpAdded,
                Value.Mtp(descriptor),
                Value.Container(ContainerId(container, host))
              )
            })
          })
        val agents =
          locations.map(found => AgentId(s"${found.agent}@$platformName"))
        val containers =
          locations.map(found => ContainerId(found.container, host))
        found
          .fold(Future.unit)(
            link.send(
              _,
              Verb.FillTable,
              Value.Agents(agents),
              Value.Containers(containers)
            )
          )
      })

  def description(node: NodeRef): Value =
    Value.NodeDescription(node, ContainerId(node.name, host), None)

  def joined(address: Endpoint, node: NodeRef): Future[Unit] = {
    val main =
      node.name.startsWith(ContainerName.Main) ||
        nodes().exists(_.name == node.name)
    registry
      .read(_.topical.contains(node.name))
      .flatMap(topical => {
        link.call(
          address,
          PlatformCommand.AddNode,
          description(node),
          Services.replicated(main, topical),
          Value.Flag(true)
        )
      })
  }
}
