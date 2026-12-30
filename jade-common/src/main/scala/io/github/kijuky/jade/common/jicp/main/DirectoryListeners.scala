// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.main

import io.github.kijuky.jade.common.jicp.replication.Recovery
import io.github.kijuky.jade.common.jicp.replication.Replicas
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.security.Guard

/** 状態の変化を受けて、それぞれが自分の後始末をします。 */
private[jade] object DirectoryListeners {

  /** いなくなったエージェントの所有者を消します。 */
  def ownership(guard: Option[Guard]): PlatformChange => Unit = {
    case PlatformChange.AgentDead(id, _) =>
      guard.foreach(_.died(id.localName))
    case PlatformChange.ContainerRemoved(_, residents) =>
      guard.foreach(found => residents.foreach(found.died))
    case _ => ()
  }

  /** バックアップのメインコンテナーに通知します。 */
  def replication(replicas: Replicas): PlatformChange => Unit = {
    case PlatformChange.AgentBorn(id, container, _) =>
      replicas.born(id, container)
    case PlatformChange.AgentDead(id, _)          => replicas.dead(id)
    case PlatformChange.ContainerRemoved(name, _) => replicas.removed(name)
    case PlatformChange.MtpInstalled(descriptor, container, _) =>
      replicas.mtp(descriptor, container, true)
    case PlatformChange.MtpRemoved(descriptor, container) =>
      replicas.mtp(descriptor, container, false)
  }

  /** 監視ツールにイベントを通知します。 */
  def introspection(local: LocalAgents): PlatformChange => Unit = {
    case PlatformChange.AgentBorn(id, container, Origin.Elsewhere) =>
      local.publish(PlatformEvent.AgentBorn(id.localName, container))
    case PlatformChange.AgentDead(id, Origin.Elsewhere) =>
      local.publish(PlatformEvent.AgentDead(id.localName))
    case PlatformChange.ContainerRemoved(name, _) =>
      local.publish(PlatformEvent.ContainerRemoved(name))
    case PlatformChange.MtpInstalled(descriptor, container, Origin.Elsewhere) =>
      descriptor.addresses.foreach(address => {
        local.publish(PlatformEvent.MtpAdded(address, container))
      })
    case PlatformChange.MtpRemoved(descriptor, container) =>
      descriptor.addresses.foreach(address => {
        local.publish(PlatformEvent.MtpRemoved(address, container))
      })
    case _ => ()
  }

  /** いなくなったエージェントのトピックの登録を外します。 */
  def topics(unsubscribe: LocalName => Unit): PlatformChange => Unit = {
    case PlatformChange.AgentDead(id, Origin.Elsewhere) =>
      unsubscribe(id.localName)
    case PlatformChange.ContainerRemoved(_, residents) =>
      residents.foreach(unsubscribe)
    case _ => ()
  }

  /** コンテナーの一覧を保存し直します。 */
  def persistence(recovery: Recovery): PlatformChange => Unit = {
    case PlatformChange.ContainerRemoved(_, _) => recovery.save()
    case _                                     => ()
  }
}
