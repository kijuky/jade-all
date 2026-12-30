// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.acl

import io.github.kijuky.jade.common.model.AclMessage

import java.nio.charset.Charset
import java.nio.charset.StandardCharsets

/** ACL メッセージの文字列表現（FIPA SC00070）の読み書きです。
  */
object AclCodec {
  val representation = "fipa.acl.rep.string.std"

  def encode(message: AclMessage): String =
    AclEncoder.encode(Base64Content.wrap(message))

  def decode(source: String): Either[String, AclMessage] =
    decode(source, StandardCharsets.UTF_8)

  /** `charset` は、長さを前置した文字列のバイト数を数える文字コードです。 */
  def decode(source: String, charset: Charset): Either[String, AclMessage] =
    AclDecoder.decode(source, charset).map(Base64Content.unwrap)
}
