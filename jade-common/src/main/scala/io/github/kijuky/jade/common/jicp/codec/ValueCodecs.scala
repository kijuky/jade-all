// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.codec

import io.github.kijuky.jade.common.jicp.codec.Wire
import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.HorizontalCommand
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.NodeId
import scodec.Attempt
import scodec.Codec
import scodec.DecodeResult
import scodec.Decoder
import scodec.Encoder
import scodec.bits.BitVector
import scodec.bits.ByteVector
import scodec.codecs

import scala.PartialFunction
import scala.annotation.tailrec
import scala.util.Try

/** コマンドと値の形です。型の番号は、このファイルの [[tagged]] にまとめています。 */
private[jade] object ValueCodecs {

  /** 値の前には、有無の真偽値があります。 */
  lazy val value: Codec[Value] =
    Wire.flag.consume(present => {
      if (present) tagged else codecs.provide[Value](Value.Null)
    })({
      case Value.Null | Value.Opaque => false
      case _                         => true
    })

  /** 件数と値の並びです。値には長さが無いので、読めない値があったら、そこで打ち切ります。 */
  private lazy val values: Codec[Seq[Value]] =
    Codec(
      Encoder[Seq[Value]](items => {
        for {
          count <- codecs.int32.encode(items.size)
          body <- value.encodeAll(items)
        } yield count ++ body
      }),
      Decoder(bits => {
        codecs.int32.decode(bits).map(count => {
          readValues(count.value, count.remainder, Vector.empty)
        })
      })
    )

  private val nodeId: Codec[NodeId] =
    codecs.int32.xmap(NodeId.apply, identity)

  val command: Codec[Command] = (codecs.int32 :: nodeId :: values).as[Command]

  @tailrec
  private def readValues(
      count: Int,
      bits: BitVector,
      read: Vector[Value]
  ): DecodeResult[Seq[Value]] = {
    def stop = DecodeResult(read :+ Value.Opaque, BitVector.empty)
    if (count <= 0) DecodeResult(read, bits)
    else {
      Try(value.decode(bits)).toOption.flatMap(_.toOption) match {
        case Some(DecodeResult(Value.Opaque, _)) | None => stop
        case Some(DecodeResult(head, rest))             =>
          readValues(count - 1, rest, read :+ head)
      }
    }
  }

  private lazy val tagged: Codec[Value] = {
    val nested = codecs.lazily(value)
    val node = NodeCodecs.node(nested)
    // principal と credentials です。JADE が書いた分は読まずに残します
    val requester =
      Codec[Option[(Value, Value)]](
        Encoder[Option[(Value, Value)]](found => {
          found.fold(Attempt.successful(BitVector.fromShort(0)))(
            (principal, credentials) => {
              val value = codecs.lazily(ValueCodecs.value)
              value
                .encode(principal)
                .flatMap(first => value.encode(credentials).map(first ++ _))
            }
          )
        }),
        Decoder[Option[(Value, Value)]](bits => {
          Attempt.successful(DecodeResult(None, bits))
        })
      )
    val horizontal =
      (Wire.utf :: Wire.utf :: Wire.optionalString :: values :: requester)
        .xmap[HorizontalCommand](
          (name, service, _, params, found) => {
            HorizontalCommand(service, name, params, found)
          },
          command => {
            (
              command.name,
              command.service,
              "",
              command.params,
              command.requester
            )
          }
        )
    val slice =
      Wire.utf :: Wire.flag.consume(codecs.conditional(_, node))(_.isDefined)
    val toSlice: (String, Option[NodeRef]) => Value =
      (proxy, ref) => {
        ref.fold(Value.Null)(Value.Slice(proxy, _))
      }
    codecs.discriminated[Value]
      .by(codecs.uint8)
      .caseP(1) { case Value.Agent(id) => id }(Value.Agent.apply)(
        LeapAgent.codec
      )
      // 配列の要素は、有無の真偽値を付けて並びます
      .caseP(2) { case Value.Agents(ids) => ids.toList }(Value.Agents.apply)(
        codecs.listOfN(
          codecs.int32,
          Wire.flag.consume(_ => LeapAgent.codec)(_ => true)
        )
      )
      .caseP(6) { case Value.Containers(ids) => ids.toList }(
        Value.Containers.apply
      )(
        codecs.listOfN(
          codecs.int32,
          Wire.flag.consume(_ => NodeCodecs.container)(_ => true)
        )
      )
      .caseP(3) { case Value.Flag(on) => on }(Value.Flag.apply)(Wire.flag)
      .caseP(5) { case Value.Container(id) => id }(Value.Container.apply)(
        NodeCodecs.container
      )
      .caseP(9) { case Value.Number(n) => n }(Value.Number.apply)(codecs.int32)
      .caseP(10) { case description: Value.NodeDescription => description }(
        identity
      )(NodeCodecs.description(nested))
      .caseP(11) { case Value.Text(text) => text }(Value.Text.apply)(Wire.utf)
      .caseP(13) { case Value.Many(items) => items.toList }(Value.Many.apply)(
        codecs.listOfN(codecs.int32, nested)
      )
      .caseP(14) { case Value.Mtp(found) => found }(Value.Mtp.apply)(
        NodeCodecs.mtp
      )
      .caseP(15) { case Value.Node(ref) => ref }(Value.Node.apply)(node)
      .caseP(17) { case found: Value.Envelope => found }(found => found)(
        envelope
      )
      .caseP(19) { case Value.Bytes(data) => data }(Value.Bytes.apply)(
        codecs.variableSizeBytes(codecs.int32, codecs.bytes)
      )
      .caseP(21)(PartialFunction.empty[Value, Value])(identity)(received)
      .caseP(22) { case Value.Address(a) => a }(Value.Address.apply)(
        NodeCodecs.address
      )
      .caseP(28) { case Value.Horizontal(c) => c }(Value.Horizontal.apply)(
        horizontal
      )
      // Java のシリアライズ形式の値は、長さがあるので読み飛ばせます
      .caseP(31) { case Value.Serialized(data) => data }(
        Value.Serialized.apply
      )(codecs.variableSizeBytes(codecs.int32, codecs.bytes))
      .caseP(32) { case Value.Service(name, kind) => (name, kind) }(
        Value.Service.apply
      )(Wire.utf :: Wire.utf)
      .caseP(35) { case Value.Message(message) => message }(
        Value.Message.apply
      )(MessageCodecs.codec)
      .caseP(37)(PartialFunction.empty[Value, List[AclMessage]])(
        Value.Messages.apply
      )(codecs.listOfN(codecs.int32, MessageCodecs.sent))
      // 36 と 33 は同じ形です。書くときは 36 を使います
      .caseP(36) { case Value.Slice(proxy, ref) => (proxy, Option(ref)) }(
        toSlice(_, _)
      )(slice)
      .caseP(33)(PartialFunction.empty[Value, (String, Option[NodeRef])])(
        toSlice(_, _)
      )(slice)
  }

  // to、from、comments、表現、長さ、文字コード、日時、intended-receiver、received、ユーザー定義の順です
  private lazy val envelope: Codec[Value.Envelope] =
    EnvelopeCodecs.envelope(codecs.lazily(value))

  private lazy val received: Codec[Value] = EnvelopeCodecs.received
}
