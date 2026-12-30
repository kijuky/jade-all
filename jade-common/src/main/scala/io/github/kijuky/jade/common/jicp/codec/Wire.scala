// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.codec

import scodec.Attempt
import scodec.Codec
import scodec.DecodeResult
import scodec.Decoder
import scodec.Encoder
import scodec.Err
import scodec.bits.BitVector
import scodec.bits.ByteVector
import scodec.codecs

import java.io.ByteArrayInputStream
import java.io.ByteArrayOutputStream
import java.io.DataInputStream
import java.io.DataOutputStream
import java.nio.charset.StandardCharsets
import scala.annotation.tailrec
import scala.util.Try

/** Java の `DataOutputStream` が書く形と、JADE が使う「有無の真偽値」の組み合わせです。 */
private[jade] object Wire {

  /** `writeBoolean` は 1 バイトで、真は 1 です。scodec の bool(8) は真を 0xff にするので使いません。 */
  val flag: Codec[Boolean] =
    codecs.byte.xmap(_ != 0, value => (if (value) 1 else 0).toByte)

  /** `writeUTF` の形です。NUL と補助文字の表し方が、ふつうの UTF-8 と違います。 */
  val utf: Codec[String] =
    codecs.variableSizeBytes(codecs.uint16, codecs.bytes).exmap(
      readUtf,
      writeUtf
    )

  /** 必ず「有り」と書く文字列です。読むときは、無ければ空文字列です。 */
  val string: Codec[String] =
    flag.consume(present => if (present) utf else codecs.provide(""))(_ => true)

  /** 空なら「無し」と書く文字列です。 */
  val optionalString: Codec[String] =
    flag.consume(present => if (present) utf else codecs.provide(""))(
      _.nonEmpty
    )

  /** 読んだ中身は使わず、いつも「無し」と書きます。 */
  val absent: Codec[Unit] = flag.xmap(_ => (), _ => false)

  /** 文字コードが壊れていても読み進める UTF-8 です。 */
  val lenientUtf8: Codec[String] =
    codecs.bytes.xmap(
      data => String(data.toArray, StandardCharsets.UTF_8),
      text => ByteVector.view(text.getBytes(StandardCharsets.UTF_8))
    )

  /** 「真、項目」の繰り返しと、最後の偽です。 */
  def linked[A](item: Codec[A]): Codec[List[A]] = {
    val prefixed =
      Encoder[A](value => item.encode(value).map(flagBits(true) ++ _))
    Codec(
      Encoder[List[A]](values => {
        prefixed.encodeAll(values).map(_ ++ flagBits(false))
      }),
      Decoder(flag.flatMap(more(item, _, Nil)).decode)
    )
  }

  /** 「項目、続きがあるか」の繰り返しです。1 つ以上あります。 */
  def chained[A](item: Codec[A]): Codec[List[A]] =
    Codec(
      Encoder[List[A]](values => {
        val last = values.size - 1
        val entry =
          Encoder[(A, Int)]({ case (value, index) =>
            item.encode(value).map(_ ++ flagBits(index < last))
          })
        entry.encodeAll(values.zipWithIndex)
      }),
      Decoder(readChain(item, _, Nil))
    )

  private def flagBits(value: Boolean): BitVector =
    BitVector.fromByte(if (value) 1 else 0)

  private def more[A](
      item: Codec[A],
      present: Boolean,
      read: List[A]
  ): Decoder[List[A]] =
    Decoder(readLinked(item, present, _, read))

  @tailrec
  private def readLinked[A](
      item: Codec[A],
      present: Boolean,
      bits: BitVector,
      read: List[A]
  ): Attempt[DecodeResult[List[A]]] =
    if (!present) Attempt.successful(DecodeResult(read.reverse, bits))
    else {
      item.decode(bits).flatMap(one => {
        flag.decode(one.remainder).map(_.map(next => (one.value, next)))
      }) match {
        case Attempt.Successful(DecodeResult((value, next), rest)) =>
          readLinked(item, next, rest, value :: read)
        case Attempt.Failure(error) => Attempt.failure(error)
      }
    }

  @tailrec
  private def readChain[A](
      item: Codec[A],
      bits: BitVector,
      read: List[A]
  ): Attempt[DecodeResult[List[A]]] =
    item.decode(bits).flatMap(one => {
      flag.decode(one.remainder).map(_.map(next => (one.value, next)))
    }) match {
      case Attempt.Successful(DecodeResult((value, true), rest)) =>
        readChain(item, rest, value :: read)
      case Attempt.Successful(DecodeResult((value, false), rest)) =>
        Attempt.successful(DecodeResult((value :: read).reverse, rest))
      case Attempt.Failure(error) => Attempt.failure(error)
    }

  private def readUtf(data: ByteVector): Attempt[String] = {
    val length = ByteVector.fromShort(data.size.toShort)
    val in = DataInputStream(ByteArrayInputStream((length ++ data).toArray))
    attempt(in.readUTF())
  }

  private def writeUtf(text: String): Attempt[ByteVector] = {
    val buffer = ByteArrayOutputStream()
    attempt(DataOutputStream(buffer).writeUTF(text))
      .map(_ => ByteVector.view(buffer.toByteArray).drop(2))
  }

  private def attempt[A](body: => A): Attempt[A] =
    Attempt.fromTry(Try(body))

  /** 失敗の理由を書いて、読み書きを失敗させます。 */
  def fail[A](reason: String): Attempt[A] =
    Attempt.failure(Err(reason))
}
