// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.codec

import io.github.kijuky.jade.common.jicp.codec.Wire
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.model.AgentId
import scodec.Codec
import scodec.codecs

import java.nio.charset.StandardCharsets

/** メッセージに付くエンベロープの形です。 */
private[jade] object EnvelopeCodecs {

  private val optionalTime: Codec[Option[Long]] =
    Wire.flag.consume(codecs.conditional(_, codecs.int64))(_.isDefined)

  private val from: Codec[Option[AgentId]] =
    Wire.flag.consume(codecs.conditional(_, LeapAgent.codec))(_.isDefined)

  def envelope(value: Codec[Value]): Codec[Value.Envelope] = {
    val layout =
      Wire.linked(LeapAgent.codec) ::
        from ::
        Wire.optionalString ::
        Wire.optionalString ::
        codecs.int64 ::
        Wire.optionalString ::
        optionalTime ::
        Wire.linked(LeapAgent.codec) ::
        value ::
        Wire.linked(Wire.optionalString :: value)
    layout.xmap(
      (to, from, _, representation, _, encoding, _, _, _, properties) => {
        Value.Envelope(
          representation.toLowerCase,
          if (encoding.isEmpty) StandardCharsets.US_ASCII.name else encoding,
          to,
          from,
          properties
        )
      },
      envelope => {
        val to = envelope.to.toList
        (
          to,
          envelope.from,
          "",
          envelope.representation,
          -1L,
          envelope.encoding,
          None,
          to,
          Value.Null,
          envelope.properties.toList
        )
      }
    )
  }

  val received: Codec[Value] =
    (Wire.optionalString :: Wire.optionalString :: optionalTime :: Wire.optionalString ::
      Wire.optionalString).xmap(
      _ => Value.Opaque,
      _ => ("", "", None, "", "")
    )

}
