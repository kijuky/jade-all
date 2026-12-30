// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.frontend

import io.github.kijuky.jade.common.jicp.codec.LeapAcl
import io.github.kijuky.jade.common.jicp.codec.LeapAgent
import io.github.kijuky.jade.common.jicp.codec.Wire
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import scodec.Attempt
import scodec.Codec
import scodec.bits.BitVector
import scodec.codecs

/** FrontEnd と BackEnd の間の値です。型の番号は JADE の `jade.imtp.leap.SerializationEngine` にあります。 */
private[jade] enum FrontValue {
  case Null
  case Text(value: String)
  case Message(payload: AclMessage)
  case Texts(values: Seq[String])
  case Flag(value: Boolean)
  case Number(value: Int)
  case Agent(id: AgentId)
}

/** FrontEnd と BackEnd の間の、コマンドと応答の番号です。 */
private[jade] enum FrontCode(val number: Int) {

  // FrontEnd が受けるコマンドです
  case CreateAgent extends FrontCode(10)
  case KillAgent extends FrontCode(11)
  case SuspendAgent extends FrontCode(12)
  case ResumeAgent extends FrontCode(13)
  case MessageIn extends FrontCode(14)
  case Synch extends FrontCode(16)

  // BackEnd が受けるコマンドです
  case BornAgent extends FrontCode(20)
  case DeadAgent extends FrontCode(21)
  case SuspendedAgent extends FrontCode(22)
  case ResumedAgent extends FrontCode(23)
  case MessageOut extends FrontCode(24)
  case ServiceInvocation extends FrontCode(25)

  // 応答です
  case Ok extends FrontCode(1)
  case Error extends FrontCode(2)
}

/** FrontEnd と BackEnd の間のコマンドと応答です。 */
private[jade] final case class FrontCommand(
    code: FrontCode,
    params: Seq[FrontValue]
)

private[jade] object FrontCommand {

  def ok(value: FrontValue): FrontCommand =
    FrontCommand(FrontCode.Ok, Seq(value))

  // JADE の誤りの応答は、想定した誤りかどうか、例外のクラス名、理由の 3 つです
  def refused(reason: String): FrontCommand =
    FrontCommand(
      FrontCode.Error,
      Seq(
        FrontValue.Flag(true),
        FrontValue.Text("jade.core.NotFoundException"),
        FrontValue.Text(reason)
      )
    )

  private val value: Codec[FrontValue] =
    codecs.discriminated[FrontValue]
      .by(codecs.uint8)
      .subcaseP(0) { case FrontValue.Null => FrontValue.Null }(
        codecs.provide(FrontValue.Null)
      )
      .subcaseP(1) { case text: FrontValue.Text => text }(
        Wire.utf.as[FrontValue.Text]
      )
      .subcaseP(2) { case message: FrontValue.Message => message }(
        LeapAcl.message.as[FrontValue.Message]
      )
      .subcaseP(3) { case texts: FrontValue.Texts => texts }(
        codecs.listOfN(codecs.uint8, Wire.utf).xmap(
          FrontValue.Texts(_),
          _.values.toList
        )
      )
      .subcaseP(4) { case flag: FrontValue.Flag => flag }(
        Wire.flag.as[FrontValue.Flag]
      )
      .subcaseP(5) { case number: FrontValue.Number => number }(
        codecs.int32.as[FrontValue.Number]
      )
      .subcaseP(6) { case agent: FrontValue.Agent => agent }(
        LeapAgent.codec.as[FrontValue.Agent]
      )

  private val code: Codec[FrontCode] =
    codecs.uint8.exmap(
      number =>
        FrontCode.values
          .find(_.number == number)
          .fold(Wire.fail(s"unsupported command $number"))(
            Attempt.successful
          ),
      found => Attempt.successful(found.number)
    )

  private val codec: Codec[FrontCommand] =
    (code :: codecs.listOfN(codecs.uint8, value)).xmap(
      (code, params) => FrontCommand(code, params),
      command => (command.code, command.params.toList)
    )

  def encode(command: FrontCommand): Array[Byte] =
    codec.encode(command).require.toByteArray

  def decode(data: Array[Byte]): FrontCommand =
    codec.decodeValue(BitVector.view(data)).require
}
