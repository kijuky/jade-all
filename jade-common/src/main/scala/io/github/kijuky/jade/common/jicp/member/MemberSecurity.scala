// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.member

import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.security.Accesses
import io.github.kijuky.jade.common.security.Login
import scodec.bits.ByteVector

import scala.PartialFunction
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** 参加したコンテナーの、権限の確認と鍵の問い合わせです。 */
private[jade] final class MemberSecurity(
    platformName: PlatformName,
    link: MainLink,
    login: Option[Login]
)(using ExecutionContext) {

  // 鍵の方式は、メインコンテナーと同じものを指定してもらいます
  def authorityKey: Future[Option[Array[Byte]]] =
    link.unlessJadeS(
      link
        .call(Verb.AuthorityKey)
        .map({
          case Value.Bytes(key) => Some(key.toArray)
          case _                => sys.error("the main container has no keys")
        })
    )(None)

  def certify(localName: LocalName, key: Array[Byte]): Future[Array[Byte]] =
    link
      .call(
        Verb.Certify,
        Value.Text(localName),
        Value.Bytes(ByteVector(key))
      )
      .map({
        case Value.Bytes(certificate) => certificate.toArray
        case other                    => sys.error(s"no certificate: $other")
      })

  def publicKey(localName: LocalName): Future[Option[Array[Byte]]] =
    link.unlessJadeS(
      link
        .call(Verb.PublicKey, Value.Text(localName))
        .map(PartialFunction.condOpt(_) { case Value.Bytes(key) =>
          key.toArray
        })
    )(None)

  // このコンテナーの方針を確かめてから、全体の方針をメインコンテナーに尋ねます
  def maySend(sender: AgentId, receiver: AgentId): Future[Boolean] = {
    val allowed =
      login.forall(found => {
        AgentName.isSystem(sender.localName) || found.policy.allows(
          Some(found.credentials.user),
          Accesses.send(s"${receiver.localName}@$platformName", None)
        )
      })
    if (!allowed) Future.successful(false)
    else {
      // JADE-S は、送る側のコンテナーで権限を確かめるので、上の確かめで足ります
      link.unlessJadeS(
        link
          .call(
            Verb.MaySend,
            Value.Agent(sender),
            Value.Agent(receiver)
          )
          .map(_ == Value.Flag(true))
      )(true)
    }
  }
}
