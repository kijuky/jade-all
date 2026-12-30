// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.registry

import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.NodeId

import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** [[Registry]] を 1 つの状態にして、変更と参照を順番に処理します。 */
private[jade] final class ContainerRegistry(
    removed: (ContainerName, Seq[LocalName]) => Unit,
    initial: Registry
) {
  private val state = AtomicReference(initial)

  /** 追加して、付けた名前を返します。 */
  def add(node: NodeRef): Future[ContainerName] =
    modify(_.add(node))

  /** エージェントのロケーションを足せたら `true` です。 */
  def claim(agent: LocalName, container: ContainerName): Future[Boolean] =
    modify(registry => {
      registry
        .claim(agent, container)
        .fold((registry, false))(next => (next, true))
    })

  /** エージェントのロケーションを変えられたら `true` です。 */
  def move(agent: LocalName, container: ContainerName): Future[Boolean] =
    modify(registry => {
      registry
        .move(agent, container)
        .fold((registry, false))(next => (next, true))
    })

  // 変更は短いので、1 つずつ順に済ませてから返します
  private def modify[A](change: Registry => (Registry, A)): Future[A] =
    Future.successful(synchronized({
      change(state.get()) match {
        case (next, answer) =>
          state.set(next)
          answer
      }
    }))

  /** コンテナーを外します。外したことと、そこに居たエージェントを `removed` に通知します。 */
  def remove(name: ContainerName): Unit = {
    removeWhere((found, _) => found == name)
  }

  def removeNode(id: NodeId): Unit = {
    removeWhere((_, node) => node.id == id)
  }

  private def removeWhere(matches: (String, NodeRef) => Boolean): Unit = {
    modify(registry => {
      val names = registry.containers.filter(matches(_, _)).keys.toSeq
      val gone = names.map(name => name -> registry.residents(name))
      (names.foldLeft(registry)(_.remove(_)), gone)
    }).foreach(_.foreach(removed(_, _)))(using ExecutionContext.parasitic)
  }

  def update(change: Registry => Registry): Unit = {
    modify(registry => (change(registry), ()))
    ()
  }

  def read[A](value: Registry => A): Future[A] =
    Future.successful(value(state.get()))

  /** コンテナーがあれば `action` を呼び、無ければ `false` です。 */
  def withNode(name: ContainerName)(
      action: NodeRef => Future[Boolean]
  ): Future[Boolean] =
    read(_.containers.get(name))
      .flatMap(_.fold(Future.successful(false))(action))(using
        ExecutionContext.parasitic
      )
}
