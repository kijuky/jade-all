// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.registry

import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.protocol.MtpDescriptor
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.jicp.registry.Services
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.runtime.Engine

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** 別のプラットフォームへの経路を、コンテナーに通知します。
  *
  * JADE のコンテナーは、通知した経路を使って外へ送り、自分のエージェントのアドレスにも加えます。
  */
private[jade] final class Routes(
    registry: ContainerRegistry,
    transport: JicpLink,
    local: LocalAgents
)(using engine: Engine) {
  private given ExecutionContext = engine.executionContext

  /** 参加したコンテナーに、ここまでの経路をすべて通知します。
    *
    * JADE のメインコンテナーと同じく、ノードの登録に応答する前に通知します。
    */
  def greet(node: NodeRef): Future[Unit] =
    for {
      address <- local.httpAddress
      _ <-
        add(
          node,
          Services.httpMtp(TransportAddress(address)),
          ContainerName.Main
        )
      routes <- registry.read(_.routes)
      _ <-
        Future.traverse(routes)({ case (descriptor, container) =>
          add(node, descriptor, container)
        })
    } yield ()

  /** コンテナーが MTP を足したことを、ほかのコンテナーに通知します。 */
  def installed(descriptor: MtpDescriptor, container: ContainerName): Unit = {
    registry.update(_.addRoute(descriptor, container))
    others(container)(add(_, descriptor, container))
  }

  def removed(descriptor: MtpDescriptor, container: ContainerName): Unit = {
    registry.update(_.removeRoute(descriptor, container))
    others(container)(tell(_, Verb.RemoveRoute, descriptor, container))
  }

  private def others(
      container: ContainerName
  )(change: NodeRef => Unit): Unit = {
    registry
      .read(_.containers)
      .foreach(_.removed(container).values.foreach(change))
  }

  private def add(
      node: NodeRef,
      descriptor: MtpDescriptor,
      container: ContainerName
  ): Future[Unit] =
    tell(node, Verb.AddRoute, descriptor, container)

  private def tell(
      node: NodeRef,
      verb: Verb,
      descriptor: MtpDescriptor,
      container: ContainerName
  ): Future[Unit] = {
    val command =
      Services.horizontal(
        node.id,
        verb,
        Value.Mtp(descriptor),
        Value.Text(container)
      )
    // 通知できなくても、コンテナーの参加は拒否しません
    transport
      .callAll(node, command)
      .map(_ => ())
      .recover(error => {
        local.warn(s"cannot tell ${node.name} about a route: $error")
      })
  }
}
