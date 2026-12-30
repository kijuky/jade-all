// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.main

import io.github.kijuky.jade.common.jicp.protocol.SecurityRequest
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.Guard
import io.github.kijuky.jade.common.security.serialization.SecurityObjects
import scodec.bits.ByteVector

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** メインコンテナーが受ける、権限と鍵のコマンドです。 */
private[jade] final class SecurityRequests(
    guard: Option[Guard],
    authority: Authority
)(using ExecutionContext) {

  def serve(request: SecurityRequest): Option[Future[Value]] =
    request match {
      case SecurityRequest.MaySend(sender, receiver) =>
        val may = guard.forall(_.maySend(sender, receiver))
        answer(Value.Flag(may))
      case SecurityRequest.Ownership(agent, requested) =>
        answer(ownership(agent, requested))
      case SecurityRequest.AuthorityKey => answer(bytes(authority.publicKey))
      case SecurityRequest.Certify(localName, key) =>
        Some(
          authority
            .certify(localName, key.toArray)
            .map(made => bytes(Some(made)))
        )
      case SecurityRequest.PublicKey(localName) =>
        answer(bytes(authority.keyOf(localName)))
      // 参加したコンテナーが受けるコマンドです
      case SecurityRequest.CheckAccess(_) => None
    }

  private def answer(value: Value): Option[Future[Value]] =
    Some(Future.successful(value))

  private def bytes(found: Option[Array[Byte]]): Value =
    found.fold(Value.Null)(data => Value.Bytes(ByteVector(data)))

  // 起動の前には所有者も指定するので、レジストリにまだ無ければ、指定されたものを返します。こちらの権限の判定は、レジストリだけを使います
  private def ownership(
      agent: Option[String],
      requested: Option[String]
  ): Value =
    agent
      .flatMap(name => {
        guard
          .flatMap(_.ownerOf(LocalName(name.takeWhile(_ != '@'))))
          .orElse(requested)
          .map(owner => {
            Value.Serialized(
              ByteVector(SecurityObjects.ownership(name, UserName(owner)))
            )
          })
      })
      .getOrElse(Value.Null)
}
