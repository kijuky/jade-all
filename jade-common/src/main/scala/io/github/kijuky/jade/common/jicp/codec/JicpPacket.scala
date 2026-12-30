// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.codec

import io.github.kijuky.jade.common.model.MediatorId
import io.github.kijuky.jade.common.model.SessionId
import scodec.Attempt
import scodec.Codec
import scodec.DecodeResult
import scodec.Err
import scodec.bits.BitVector
import scodec.bits.ByteVector
import scodec.codecs

import java.nio.charset.StandardCharsets
import scala.annotation.tailrec

/** JICP の枠の種類です。 */
private[jade] enum PacketType {
  case Command
  case Response
  case KeepAlive

  /** FrontEnd が、代わりのコンテナー（BackEnd）を作るように頼みます。 */
  case CreateMediator

  /** 作った BackEnd に、接続を足します。 */
  case ConnectMediator
  case Error

  /** ほかの種類です。 */
  private case Other(value: Int)

  def number: Int =
    this match {
      case Command         => 0
      case Response        => 1
      case KeepAlive       => 2
      case CreateMediator  => 22
      case ConnectMediator => 23
      case Error           => 100
      case Other(value)    => value
    }
}

private[jade] object PacketType {

  private val known =
    Seq(Command, Response, KeepAlive, CreateMediator, ConnectMediator, Error)

  def of(number: Int): PacketType =
    known.find(_.number == number).getOrElse(Other(number))
}

/** JICP の 1 つの枠です。
  *
  * 種類 1 バイト、フラグ 1 バイト、フラグに応じてセッション番号と宛先、長さ 4 バイト（下位から）と本体の順です。
  */
private[jade] final case class JicpPacket(
    packetType: PacketType,
    info: Int,
    data: Array[Byte],
    session: Option[SessionId],
    recipient: Option[MediatorId]
) {
  def encode: ByteVector =
    JicpPacket.codec.encode(this).require.bytes
}

private[jade] object JicpPacket {
  private val RecipientPresent = 2
  private val SessionPresent = 4
  private val DataPresent = 8
  val Terminated = 64

  private val MaxSize = 10_000_000

  /** セッションの番号も宛先も無い枠です。 */
  def apply(packetType: PacketType, info: Int, data: Array[Byte]): JicpPacket =
    JicpPacket(packetType, info, data, None, None)

  // 長さは下位のバイトから並びます
  private val length: Codec[Int] =
    codecs.int32L.exmap(
      size => {
        if (size >= 0 && size <= MaxSize) Attempt.successful(size)
        else Wire.fail(s"invalid packet size $size")
      },
      Attempt.successful
    )

  private val sessionId: Codec[SessionId] =
    codecs.uint8.xmap(SessionId.apply, identity)

  private val packetType: Codec[PacketType] =
    codecs.uint8.xmap(PacketType.of, _.number)

  private val codec: Codec[JicpPacket] =
    (packetType :: codecs.uint8.flatPrepend(info => {
      codecs.conditional((info & SessionPresent) != 0, sessionId) ::
        codecs.conditional(
          (info & RecipientPresent) != 0,
          codecs.variableSizeBytes(codecs.uint8, codecs.bytes)
        ) ::
        codecs.conditional(
          (info & DataPresent) != 0,
          codecs.variableSizeBytes(length, codecs.bytes)
        )
    })).xmap(
      (packetType, info, session, recipient, data) => {
        val body = data.fold(Array.emptyByteArray)(_.toArray)
        val to =
          recipient.map(bytes => {
            MediatorId(String(bytes.toArray, StandardCharsets.ISO_8859_1))
          })
        JicpPacket(packetType, info, body, session, to)
      },
      packet => {
        val present =
          DataPresent |
            packet.session.fold(0)(_ => SessionPresent) |
            packet.recipient.fold(0)(_ => RecipientPresent)
        val info = packet.info | present
        val body = Some(ByteVector.view(packet.data))
        val to =
          packet.recipient.map(name => {
            ByteVector.view(name.getBytes(StandardCharsets.ISO_8859_1))
          })
        (packet.packetType, info, packet.session, to, body)
      }
    )

  /** TCP で届いた `chunk` を、前に残った `rest` につないで枠に区切ります。返すのは、まだ枠にならない残りと、区切れた枠です。 */
  def feed(
      rest: BitVector,
      chunk: ByteVector
  ): (BitVector, Vector[JicpPacket]) =
    split(rest ++ chunk.bits, Vector.empty)

  // 枠の途中までしか届いていなければ、残りを次に回します。BitVector はつなげても写さないので、
  // 大きい枠が少しずつ届いても、読み直しの手間は増えません
  @tailrec
  private def split(
      buffer: BitVector,
      packets: Vector[JicpPacket]
  ): (BitVector, Vector[JicpPacket]) =
    codec.decode(buffer) match {
      case Attempt.Successful(DecodeResult(packet, rest)) =>
        split(rest, packets :+ packet)
      case Attempt.Failure(_: Err.InsufficientBits) => (buffer, packets)
      case Attempt.Failure(error)                   => sys.error(error.message)
    }
}
