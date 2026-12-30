// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.codec

import io.github.kijuky.jade.common.jicp.codec.Wire
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.ReplyId
import scodec.Attempt
import scodec.Codec
import scodec.bits.BitVector
import scodec.bits.ByteVector
import scodec.codecs

import java.time.Instant

/** JADE のコンテナー間で使う、ACL メッセージのバイナリ表現（LEAP）です。 */
private[jade] object LeapAcl {

  /** LEAP の形の 1 通を読みます。 */
  def decode(data: Array[Byte]): Either[String, AclMessage] =
    message
      .decodeValue(BitVector(data))
      .toEither
      .left
      .map(_.message)
  // 添字が JADE の ACLMessage の定数です
  private val performatives: Vector[Performative] = {
    Vector(
      Performative.AcceptProposal,
      Performative.Agree,
      Performative.Cancel,
      Performative.Cfp,
      Performative.Confirm,
      Performative.Disconfirm,
      Performative.Failure
    ) ++
      Vector(
        Performative.Inform,
        Performative.InformIf,
        Performative.InformRef,
        Performative.NotUnderstood,
        Performative.Propose,
        Performative.QueryIf
      ) ++
      Vector(
        Performative.QueryRef,
        Performative.Refuse,
        Performative.RejectProposal,
        Performative.Request,
        Performative.RequestWhen
      ) ++
      Vector(
        Performative.RequestWhenever,
        Performative.Subscribe,
        Performative.Proxy,
        Performative.Propagate
      )
  }

  private val performative: Codec[Performative] =
    codecs.uint8.exmap(
      index =>
        performatives
          .lift(index)
          .fold(Wire.fail(s"unknown performative: $index"))(Attempt.successful),
      value => Attempt.successful(performatives.indexOf(value))
    )

  // presence の上の位から順に、sender、language から reply-with までです
  private val Sender = 0x80
  private val TextBits = Seq(0x40, 0x20, 0x10, 0x08, 0x04, 0x02, 0x01)
  private val ReplyBy = 0x80

  // JADE はユーザー定義の項目の数を 6 ビットで書くので、これより多くは送れません
  private val MaxProperties = 0x3f

  private val property: Codec[(String, String)] = Wire.utf :: Wire.utf

  private val texts: AclMessage => Seq[String] =
    message => {
      Seq(
        message.language,
        message.ontology,
        message.encoding,
        message.protocol,
        message.conversationId,
        message.inReplyTo,
        message.replyWith
      )
    }

  private def optionalTexts(presence: Int): Codec[List[String]] = {
    val present = TextBits.map(bit => (presence & bit) != 0)
    codecs.listOfN(codecs.provide(present.count(identity)), Wire.utf).xmap(
      values => {
        val rest = values.iterator
        present.map(has => if (has) rest.next() else "").toList
      },
      _.filter(_.nonEmpty)
    )
  }

  private final case class Body(data: Option[ByteVector], text: String)

  private val byteSequence: Codec[Body] =
    codecs.variableSizeBytes(codecs.int32, codecs.bytes).xmap(
      data => Body(Some(data), ""),
      body => {
        body.data.getOrElse(ByteVector.empty)
      }
    )

  private val textContent: Codec[Body] =
    codecs.variableSizeBytes(codecs.int32, Wire.lenientUtf8).xmap(
      Body(None, _),
      _.text
    )

  // 内容の種類は、0 が無し、1 が文字列、2 がバイト列です
  private val content: Codec[Body] =
    codecs.uint8.consume({
      case 0 => codecs.provide(Body(None, ""))
      case 2 => byteSequence
      case _ => textContent
    })({
      case Body(Some(_), _) => 2
      case Body(None, "")   => 0
      case _                => 1
    })

  val message: Codec[AclMessage] =
    performative
      .flatZip(_ => codecs.uint8 :: codecs.uint8)
      .flatPrepend((_, presence) => {
        val (first, second) = presence
        codecs.conditional((first & Sender) != 0, LeapAgent.codec) ::
          optionalTexts(first) ::
          codecs.conditional((second & ReplyBy) != 0, codecs.int64) ::
          codecs.listOfN(codecs.provide(second & MaxProperties), property) ::
          Wire.linked(LeapAgent.codec) ::
          Wire.linked(LeapAgent.codec) ::
          content
      })
      .exmap(
        {
          case (
                (kind, _),
                sender,
                values,
                replyBy,
                properties,
                receivers,
                replyTo,
                body
              ) =>
            Attempt.successful(
              AclMessage(kind, receivers, body.text).copy(
                sender = sender,
                replyTo = replyTo,
                byteContent = body.data,
                language = values(0),
                ontology = values(1),
                encoding = values(2),
                protocol = values(3),
                conversationId = ConversationId(values(4)),
                inReplyTo = ReplyId(values(5)),
                replyWith = ReplyId(values(6)),
                replyBy = replyBy.map(Instant.ofEpochMilli),
                userParameters = properties.toMap
              )
            )
        },
        message => {
          val values = texts(message).toList
          val properties = message.userParameters.toList
          if (properties.size > MaxProperties)
            Wire.fail(s"cannot send more than $MaxProperties user parameters")
          else {
            val bits =
              TextBits.zip(values).collect {
                case (bit, value) if value.nonEmpty => bit
              }
            val first = bits.sum | (if (message.sender.isEmpty) 0 else Sender)
            val second =
              properties.size | (if (message.replyBy.isEmpty) 0 else ReplyBy)
            Attempt.successful(
              (
                (message.performative, (first, second)),
                message.sender,
                values,
                message.replyBy.map(_.toEpochMilli),
                properties,
                message.receivers.toList,
                message.replyTo.toList,
                Body(message.byteContent, message.content)
              )
            )
          }
        }
      )
}
