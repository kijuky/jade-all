// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.registry

import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.member.LocalNode
import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.NodeCommand
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.model.ContainerName

import scala.concurrent.ExecutionContext

/** 参加したコンテナーの生存を確かめ、応答しなくなったら一覧から外します。 */
private[jade] final class NodeMonitor(
    registry: ContainerRegistry,
    transport: JicpLink,
    node: LocalNode
)(using ExecutionContext) {

  // 相手が終了するか、つながらなくなるまで、生存を確かめます
  def watch(name: ContainerName): Unit = {
    registry
      .read(_.containers.get(name))
      .foreach(_.foreach(found => {
        val ping =
          Command(
            NodeCommand.PingBlocking.code,
            found.id,
            Seq(Value.Flag(true))
          )
        transport
          .callAll(found, ping)
          .onComplete(answers => {
            val alive =
              answers.toOption.exists(
                _.forall(_.params != Seq(Value.Flag(true)))
              )
            // こちらを閉じた後は、相手を外しません。残した一覧から消えてしまいます
            if (!node.exited) {
              if (alive) watch(name)
              else registry.remove(name)
            }
          })
      }))
  }
}
