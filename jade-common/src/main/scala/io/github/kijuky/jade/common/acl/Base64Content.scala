// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.acl

import io.github.kijuky.jade.common.model.AclMessage
import scodec.bits.ByteVector

import java.util.Base64
import scala.util.Try

/** 文字列表現では、バイト列の内容を Base64 にして、ユーザー定義の項目でそれと示します。JADE と同じ形です。 */
private[jade] object Base64Content {
  private val Key = "JADE-Encoding"
  private val Value = "Base64"

  def wrap(message: AclMessage): AclMessage =
    message.byteContent.fold(message)(data => {
      message.copy(
        content = Base64.getEncoder.encodeToString(data.toArray),
        byteContent = None,
        userParameters = message.userParameters.updated(Key, Value)
      )
    })

  /** 読めない Base64 は、書かれたとおりの内容のままにします。 */
  def unwrap(message: AclMessage): AclMessage =
    message.userParameters
      .get(Key)
      .filter(_.equalsIgnoreCase(Value))
      .flatMap(_ => Try(Base64.getMimeDecoder.decode(message.content)).toOption)
      .fold(message)(data => {
        message.copy(
          content = "",
          byteContent = Some(ByteVector(data)),
          userParameters = message.userParameters.removed(Key)
        )
      })
}
