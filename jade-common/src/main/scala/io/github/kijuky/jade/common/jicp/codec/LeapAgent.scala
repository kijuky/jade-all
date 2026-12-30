// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.codec

import io.github.kijuky.jade.common.jicp.codec.Wire
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import scodec.Attempt
import scodec.Codec
import scodec.codecs

/** LEAP の形のエージェントの識別子です。 */
private[jade] object LeapAgent {

  // JADE はユーザー定義の項目の数を 5 ビットで書きます
  private val MaxSlots = 0x1f

  private val property: Codec[(String, String)] = Wire.utf :: Wire.utf

  val codec: Codec[AgentId] =
    codecs.uint8
      .flatPrepend(presence => {
        codecs.conditional((presence & 0x80) != 0, Wire.utf) ::
          codecs.conditional((presence & 0x40) != 0, Wire.chained(Wire.utf)) ::
          codecs.conditional(
            (presence & 0x20) != 0,
            Wire.chained(codecs.lazily(codec))
          ) ::
          codecs.listOfN(codecs.provide(presence & MaxSlots), property)
      })
      .exmap(
        (_, name, addresses, resolvers, slots) => {
          Attempt.successful(
            AgentId(
              name.getOrElse(""),
              addresses.getOrElse(Nil).map(TransportAddress.apply),
              resolvers.getOrElse(Nil),
              slots.toMap
            )
          )
        },
        id => {
          if (id.userSlots.size > MaxSlots)
            Wire.fail(s"cannot send more than $MaxSlots slots of an agent")
          else {
            val addresses =
              Option.when(id.addresses.nonEmpty)(id.addresses.toList)
            val resolvers =
              Option.when(id.resolvers.nonEmpty)(id.resolvers.toList)
            val presence =
              0x80 | (if (addresses.isEmpty) 0 else 0x40) |
                (if (resolvers.isEmpty) 0 else 0x20) | id.userSlots.size
            Attempt.successful(
              (
                presence,
                Some(id.name),
                addresses,
                resolvers,
                id.userSlots.toList
              )
            )
          }
        }
      )
}
