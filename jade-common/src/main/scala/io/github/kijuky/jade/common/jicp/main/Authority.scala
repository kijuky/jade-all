// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.main

import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.security.crypto.Algorithms
import io.github.kijuky.jade.common.security.crypto.KeyAuthority

import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** メインコンテナーが持つ、署名と暗号化の鍵の認証局です。 */
private[jade] final class Authority(using ExecutionContext) {
  private val made = AtomicReference(Option.empty[KeyAuthority])

  /** 認証局が無ければ作って、その公開鍵を返します。 */
  def create(algorithms: Algorithms): Future[Option[Array[Byte]]] =
    Future({
      val authority = KeyAuthority(algorithms)
      made.compareAndSet(None, Some(authority))
      publicKey
    })

  def publicKey: Option[Array[Byte]] =
    made.get().map(_.publicKey)

  def certify(localName: LocalName, key: Array[Byte]): Future[Array[Byte]] =
    made
      .get()
      .fold[Future[Array[Byte]]](
        Future.failed(IllegalStateException("no authority"))
      )(authority => {
        Future(authority.certify(localName, key))
      })

  def keyOf(localName: LocalName): Option[Array[Byte]] =
    made.get().flatMap(_.keyOf(localName))
}
