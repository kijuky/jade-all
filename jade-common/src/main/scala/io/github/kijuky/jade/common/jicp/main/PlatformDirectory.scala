// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.main

import io.github.kijuky.jade.common.jicp.protocol.MtpDescriptor
import io.github.kijuky.jade.common.jicp.registry.ContainerRegistry
import io.github.kijuky.jade.common.jicp.registry.Routes
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** プラットフォームの状態を変える、唯一の場所です。変わったことは、1 つの [[PlatformChange]] にして全員に通知します。 */
private[jade] final class PlatformDirectory(
    registry: ContainerRegistry,
    routes: Routes,
    listeners: Seq[PlatformChange => Unit]
)(using ExecutionContext) {

  private def announce(change: PlatformChange): Unit =
    listeners.foreach(_.apply(change))

  /** 同じ名前のエージェントがいれば、何もせずに `false` を返します。 */
  def born(
      id: AgentId,
      container: ContainerName,
      origin: Origin
  ): Future[Boolean] =
    registry
      .claim(id.localName, container)
      .map(claimed => {
        if (claimed) announce(PlatformChange.AgentBorn(id, container, origin))
        claimed
      })

  def dead(id: AgentId, origin: Origin): Unit = {
    registry.update(_.forget(id.localName))
    announce(PlatformChange.AgentDead(id, origin))
  }

  /** レジストリから外れたコンテナーを通知します。 */
  def containerRemoved(name: ContainerName, residents: Seq[LocalName]): Unit =
    announce(PlatformChange.ContainerRemoved(name, residents))

  def mtpInstalled(
      descriptor: MtpDescriptor,
      container: ContainerName,
      origin: Origin
  ): Unit = {
    routes.installed(descriptor, container)
    announce(PlatformChange.MtpInstalled(descriptor, container, origin))
  }

  def mtpRemoved(descriptor: MtpDescriptor, container: ContainerName): Unit = {
    routes.removed(descriptor, container)
    announce(PlatformChange.MtpRemoved(descriptor, container))
  }
}
