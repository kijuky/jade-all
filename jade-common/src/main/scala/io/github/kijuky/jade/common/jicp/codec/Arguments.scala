// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.codec

import io.github.kijuky.jade.common.jicp.protocol.Value

import java.io.ByteArrayInputStream
import java.io.ObjectInputFilter
import java.io.ObjectInputStream
import scala.util.Try
import scala.util.Using

/** create-agent の引数（Java のシリアライズ形式の `Object[]`）から、文字列を読みます。 */
private[jade] object Arguments {
  // 外から届くバイト列なので、文字列とその配列のほかは読みません
  private val filter =
    ObjectInputFilter.Config.createFilter(
      "java.lang.Object;java.lang.String;!*"
    )

  def read(value: Value): Seq[String] =
    value match {
      case Value.Serialized(data) =>
        Try(
          Using.resource(
            ObjectInputStream(ByteArrayInputStream(data.toArray))
          )(in => {
            in.setObjectInputFilter(filter)
            in.readObject() match {
              case items: Array[AnyRef] => items.toSeq.map(String.valueOf)
              case _                    => Nil
            }
          })
        ).getOrElse(Nil)
      case _ => Nil
    }
}
