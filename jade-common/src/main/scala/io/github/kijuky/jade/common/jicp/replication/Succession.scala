// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.replication

import io.github.kijuky.jade.common.jicp.registry.NodeMonitor
import io.github.kijuky.jade.common.local.LocalAgents

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** バックアップが引き継いだ状態を、新しいメインコンテナーの持ち物にします。 */
private[jade] final class Succession(
    monitor: NodeMonitor,
    replicas: Replicas,
    recovery: Recovery,
    local: LocalAgents
)(using ExecutionContext) {

  /** 引き継いだコンテナーに、メインコンテナーが代わったことを通知して、監視を始めます。 */
  def inherit(snapshot: Snapshot): Future[Unit] = {
    snapshot.topics.foreach(local.topics.change(_, true))
    snapshot.registry.containers.keys.foreach(monitor.watch)
    replicas.inherit(snapshot.behind, snapshot.leader)
    Future
      .traverse(snapshot.registry.containers.values.toSeq)(
        recovery.tell(_, snapshot.address)
      )
      .map(_ => ())
  }
}
