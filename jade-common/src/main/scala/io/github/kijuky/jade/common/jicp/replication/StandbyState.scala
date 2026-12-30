// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.replication

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.ContainerId
import io.github.kijuky.jade.common.jicp.protocol.ManagerAddress
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.NodeService
import io.github.kijuky.jade.common.jicp.protocol.PlatformCommand
import io.github.kijuky.jade.common.jicp.protocol.ReplicationRequest
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.registry.Registry
import io.github.kijuky.jade.common.jicp.registry.Services
import io.github.kijuky.jade.common.local.Registration
import io.github.kijuky.jade.common.local.Topics
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.NodeId
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress

import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicReference

/** バックアップのメインコンテナーが、動いているメインコンテナーからコピーした状態です。
  *
  * @param own このバックアップのアドレスです
  */
private[jade] final class StandbyState(own: Endpoint) {
  private val registry = AtomicReference(Registry())
  private val topics = Topics()

  /** 先に登録したバックアップです。居る間は、そちらが引き継ぎます。 */
  private val ahead = AtomicReference(Vector.empty[NodeRef])
  private val joined = AtomicBoolean()

  /** 後から登録したバックアップです。引き継ぐと受け持ちます。 */
  private val behind = AtomicReference(Vector.empty[Replicas.Replica])

  /** このメインコンテナーを 0 番とする、リングの番号です。 */
  def label: Int =
    ahead.get().size + 1

  /** 登録し直す前に、コピーした状態を捨てます。 */
  def reset(): Unit = {
    registry.set(Registry())
    ahead.set(Vector.empty)
    joined.set(false)
    behind.set(Vector.empty)
  }

  /** この後に参加するバックアップは、自分より後ろです。 */
  def markJoined(): Unit =
    joined.set(true)

  def first: Option[NodeRef] =
    ahead.get().headOption

  def drop(gone: NodeRef): Unit = {
    ahead.updateAndGet(_.filterNot(_ == gone))
    ()
  }

  /** 先頭のバックアップが引き継ぎました。 */
  def promoteFirst(): Unit = {
    ahead.updateAndGet(_.drop(1))
    ()
  }

  def containerAt(endpoint: Endpoint): Option[NodeRef] =
    registry.get().containers.values
      .find(_.addresses.exists(_.port == endpoint.port))

  def snapshot(
      platformName: PlatformName,
      leader: Endpoint,
      name: ContainerName
  ): Snapshot = {
    val gone =
      containerAt(leader).getOrElse(
        NodeRef(ContainerName.Main, NodeId(0), platformName, Seq(leader))
      )
    Snapshot(
      platformName,
      TransportAddress(ManagerAddress.write(leader)),
      registry.get(),
      topics.all,
      gone,
      name,
      behind.get()
    )
  }

  // コンテナーとバックアップの増減です
  def replicate(command: Command): Unit = {
    (PlatformCommand.of(command.code), command.params) match {
      case (
            Some(PlatformCommand.AddNode),
            Value.NodeDescription(added, container, _) +: rest
          ) =>
        born(added, container.name, rest)
      case (Some(PlatformCommand.AddReplica), Value.Text(manager) +: _) =>
        val address = ManagerAddress.read(TransportAddress(manager))
        if (joined.get() && address != own) {
          behind.updateAndGet(found => {
            found.filterNot(_.manager == manager) :+
              Replicas.Replica(TransportAddress(manager), address, None)
          })
          ()
        }
      case (Some(PlatformCommand.RemoveReplica), Value.Text(manager) +: _) =>
        behind.updateAndGet(_.filterNot(_.manager == manager))
        ()
      case (
            Some(PlatformCommand.RemoveNode),
            Value.NodeDescription(removed, _, _) +: _
          ) =>
        registry.updateAndGet(_.remove(removed.name))
        ahead.updateAndGet(_.filterNot(_.name == removed.name))
        behind.updateAndGet(_.filterNot(_.node.exists(_.name == removed.name)))
        ()
      case _ => ()
    }
  }

  def subscribe(registration: Registration, registered: Boolean): Unit =
    topics.change(registration, registered)

  /** エージェントの増減と MTP をコピーします。 */
  def copy(request: ReplicationRequest): Unit = {
    request match {
      case ReplicationRequest.FillTable(placed)   => placed.foreach(place)
      case ReplicationRequest.Born(id, container) => place(id, container)
      case ReplicationRequest.Dead(id)            =>
        registry.updateAndGet(_.forget(id.localName))
        topics.forget(id.localName)
      case ReplicationRequest.MtpInstalled(mtp, container) =>
        registry.updateAndGet(_.addRoute(mtp, container))
      case ReplicationRequest.MtpRemoved(mtp, container) =>
        registry.updateAndGet(_.removeRoute(mtp, container))
      case ReplicationRequest.GetLabel | ReplicationRequest.GetAddress |
          ReplicationRequest.AddReplica(_) | ReplicationRequest.Ignored =>
        ()
    }
    ()
  }

  private def born(
      added: NodeRef,
      name: ContainerName,
      rest: Seq[Value]
  ): Unit = {
    // 相手は、自分のノードも通知してくることがあります
    val other = !added.addresses.contains(own)
    if (other && isReplica(name, rest.headOption)) {
      val node = added.copy(name = name)
      if (joined.get()) behind.updateAndGet(_.map(attach(_, node)))
      else ahead.updateAndGet(_ :+ node)
    }
    val topical = Services.provides(rest.headOption, NodeService.Topics)
    registry.updateAndGet(found => {
      found.copy(
        containers = found.containers.updated(name, added.copy(name = name)),
        // 引き継いだ後の登録も、このコンテナーに通知します
        topical = if (topical) found.topical + name else found.topical
      )
    })
    ()
  }

  private def attach(
      replica: Replicas.Replica,
      node: NodeRef
  ): Replicas.Replica =
    if (
      replica.node.isEmpty &&
      node.addresses.exists(_.port == replica.address.port)
    ) replica.copy(node = Some(node))
    else replica

  private def isReplica(
      name: ContainerName,
      services: Option[Value]
  ): Boolean =
    name != ContainerName.Main &&
      Services.provides(services, NodeService.MainReplication)

  private def place(id: AgentId, container: ContainerId): Unit = {
    registry.updateAndGet(found => {
      found
        .forget(id.localName)
        .claim(id.localName, container.name)
        .getOrElse(found)
    })
    ()
  }
}
