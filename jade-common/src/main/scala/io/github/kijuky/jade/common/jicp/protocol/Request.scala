// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.protocol

import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.TransportAddress
import scodec.bits.ByteVector

/** ほかのコンテナーから届くコマンドを、通信の形から 1 回だけ型にしたものです。 */
private[jade] type Request =
  AgentRequest | MessagingRequest | SecurityRequest | ReplicationRequest |
    UnsupportedRequest

/** `jade.core.Agent` の状態の番号を持ちます。 */
private[jade] enum AgentState(val code: Int) {
  case Active extends AgentState(2)
  case Suspended extends AgentState(4)
}

/** エージェントとコンテナーの管理です。 */
private[jade] enum AgentRequest {
  case Born(id: AgentId, container: ContainerName)
  case Dead(id: AgentId)
  case Suspended(id: AgentId)
  case Resumed(id: AgentId)
  case Transfer(id: AgentId, from: ContainerName, to: ContainerName)
  case Kill(id: AgentId)
  case ChangeState(id: AgentId, state: AgentState)
  case Create(id: AgentId, className: ClassName, arguments: Seq[String])
  case ExitContainer
}

/** メッセージの配送と経路です。 */
private[jade] enum MessagingRequest {
  case RouteOut(
      envelope: Value.Envelope,
      payload: ByteVector,
      receiver: AgentId,
      address: TransportAddress
  )
  case MtpInstalled(descriptor: MtpDescriptor, container: ContainerName)
  case MtpRemoved(descriptor: MtpDescriptor, container: ContainerName)
  case Locate(id: AgentId)

  /** 受け取るだけの通知です。 */
  case Notice
}

/** 権限と鍵です。 */
private[jade] enum SecurityRequest {
  case MaySend(sender: AgentId, receiver: AgentId)

  /** `agent` の所有者の証明の問い合わせです。`requested` は、尋ねる側が指定した所有者です。 */
  case Ownership(agent: Option[String], requested: Option[String])
  case AuthorityKey
  case Certify(localName: LocalName, key: ByteVector)
  case PublicKey(localName: LocalName)

  /** ユーザー、権限の種類、操作、条件の名前と値の順の並びです。 */
  case CheckAccess(words: Seq[String])
}

/** メインコンテナーとバックアップの間の、レプリケーションのコマンドです。 */
private[jade] enum ReplicationRequest {

  /** バックアップの、リングの番号の問い合わせです。 */
  case GetLabel
  case GetAddress

  /** `name` を名乗るバックアップが、状態を求めています。 */
  case AddReplica(name: ContainerName)

  /** 動いているエージェントと、そのロケーションの表です。 */
  case FillTable(placed: Seq[(AgentId, ContainerId)])
  case Born(id: AgentId, container: ContainerId)
  case Dead(id: AgentId)
  case MtpInstalled(descriptor: MtpDescriptor, container: ContainerName)
  case MtpRemoved(descriptor: MtpDescriptor, container: ContainerName)

  /** 何もしなくてよいコマンドです。 */
  case Ignored
}

private[jade] final case class UnsupportedRequest(label: String)
