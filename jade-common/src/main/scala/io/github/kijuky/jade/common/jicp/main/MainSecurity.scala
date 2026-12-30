// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.main

import io.github.kijuky.jade.common.local.IntraPlatform
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.security.Guard
import io.github.kijuky.jade.common.security.crypto.Algorithms

import scala.concurrent.Future

/** メインコンテナーの、鍵と権限の役割です。 */
private[jade] trait MainSecurity extends IntraPlatform {
  protected def guard: Option[Guard]
  protected def authority: Authority

  override def keys(algorithms: Algorithms): Future[Option[Array[Byte]]] =
    authority.create(algorithms)

  override def certify(
      localName: LocalName,
      key: Array[Byte]
  ): Future[Array[Byte]] =
    authority.certify(localName, key)

  override def publicKey(localName: LocalName): Future[Option[Array[Byte]]] =
    Future.successful(authority.keyOf(localName))

  override val secured: Boolean = guard.isDefined

  override def maySend(sender: AgentId, receiver: AgentId): Future[Boolean] =
    Future.successful(guard.forall(_.maySend(sender, receiver)))
}
