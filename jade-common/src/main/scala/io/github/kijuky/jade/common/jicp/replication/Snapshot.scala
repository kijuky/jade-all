// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.replication

import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.registry.Registry
import io.github.kijuky.jade.common.local.Registration
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress

/** バックアップのメインコンテナーが引き継ぐ、メインコンテナーの状態です。
  *
  * @param address メインコンテナーがコンテナーを受け付けていた、`jicp://` で始まるアドレスです
  * @param registry コンテナーとエージェントのロケーションです
  * @param topics トピックの登録です
  * @param leader メインコンテナーのノードの名前です
  * @param own コピーしていたバックアップの、ノードの名前です
  * @param behind 後から登録したバックアップです。引き継いだメインコンテナーが受け持ちます
  */
private[jade] final case class Snapshot(
    platformName: PlatformName,
    address: TransportAddress,
    registry: Registry,
    topics: Seq[Registration],
    leader: NodeRef,
    own: ContainerName,
    behind: Seq[Replicas.Replica]
) {

  /** メインコンテナーと一緒に止まったエージェントと、バックアップをやめるノードを外します。 */
  def survivors: Snapshot = {
    val lost = registry.residents(leader.name)
    val kept = lost.foldLeft(registry)(_.forget(_))
    copy(
      registry = kept.remove(leader.name).remove(own),
      topics =
        topics.filterNot(registration => {
          lost.exists(_.equalsIgnoreCase(registration.agent.localName))
        })
    )
  }
}
