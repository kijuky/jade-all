// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.replication

import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.member.LocalNode
import io.github.kijuky.jade.common.jicp.protocol.ContainerId
import io.github.kijuky.jade.common.jicp.protocol.ManagerAddress
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.PlatformCommand
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.jicp.registry.Services
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress

import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** メインコンテナーに、こちらをバックアップとして登録します。 */
private[jade] final class ReplicaRegistration(
    leader: LeaderLink,
    state: StandbyState,
    transport: JicpLink,
    node: LocalNode
)(using ExecutionContext) {

  private val current = AtomicReference(NodeRef.Unnamed)

  /** バックアップとして名乗っている、コンテナーの名前です。 */
  def name: ContainerName =
    current.get()

  /** バックアップどうしを見分ける、こちらのアドレスです。 */
  def own: TransportAddress =
    ManagerAddress.write(transport.address)

  /** バックアップとして登録して、状態を受け取ります。プラットフォームの名前を返します。 */
  def register(): Future[PlatformName] = {
    state.reset()
    for {
      named <- leader.platform(PlatformCommand.GetPlatformName)
      platformName =
        named match {
          case Value.Text(found) => found
          case other             => sys.error(s"not a main container: $other")
        }
      // この応答の前に、相手はここまでのコンテナーを通知してきます
      _ <-
        leader.platform(
          PlatformCommand.AddReplica,
          Value.Text(own),
          Value.Flag(false)
        )
      self =
        NodeRef(
          NodeRef.Unnamed,
          node.id,
          PlatformName(platformName),
          Seq(transport.address)
        )
      added <-
        leader.platform(
          PlatformCommand.AddNode,
          describe(self),
          Services.standbyDescriptions,
          Value.Flag(false)
        )
      name =
        added match {
          case Value.Text(found) => found
          case other             => sys.error(s"cannot join: $other")
        }
      _ = state.markJoined()
      _ = current.set(ContainerName(name))
      main =
        state
          .containerAt(leader.endpoint)
          .getOrElse(sys.error("the main container is unknown"))
      // 相手は、動いているエージェントの表を通知してきます
      _ <-
        leader.send(
          Services.horizontal(
            main.id,
            Verb.AddReplica,
            Value.Text(name),
            Value.Text(own),
            Value.Number(state.label),
            describe(self.copy(name = ContainerName(name))),
            Services.standbyDescriptions
          )
        )
    } yield PlatformName(platformName)
  }

  private def describe(ref: NodeRef): Value =
    Value.NodeDescription(
      ref,
      ContainerId(ref.name, transport.address.host),
      None
    )
}
