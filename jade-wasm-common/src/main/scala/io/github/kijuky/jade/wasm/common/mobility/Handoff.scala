package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.wasm.common.AgentKind
import io.github.kijuky.jade.wasm.common.Need
import scodec.bits.ByteVector

/** 移動の会話で交わす内容です（wiki の「WASM エージェントの移動プロトコル」の「移動の会話」）。 */
private[wasm] enum Handoff(val performative: Performative) {

  /** 移動を頼みます。 */
  case Move(
      name: LocalName,
      identity: Identity,
      kind: AgentKind,
      needs: Seq[Need],
      abi: String,
      codeSize: Long,
      dataSize: Long
  ) extends Handoff(Performative.Request)

  /** 受け入れます。`needed` は、モジュールも送ってほしいことを表します。 */
  case Agreed(needed: Boolean) extends Handoff(Performative.Agree)

  case Create(data: ByteVector, code: Option[ByteVector])
      extends Handoff(Performative.Request)
  case Created extends Handoff(Performative.Inform)
  case Transfer extends Handoff(Performative.Request)
  case Transferred extends Handoff(Performative.Inform)
  case Cancelled extends Handoff(Performative.Cancel)

  /** 受け入れを拒否します。 */
  case Refused(reason: Reason) extends Handoff(Performative.Refuse)

  /** 作れなかったことや、届かなかったことを表します。 */
  case Failed(reason: Reason) extends Handoff(Performative.Failure)

  /** 元の名前に届いたメッセージを、移動先に転送します。 */
  case Forwarded(message: AclMessage) extends Handoff(Performative.Propagate)

  /** 受け入れエージェントが、同じプラットフォームに残る転送エージェントに、戻ってきたことを通知します。通信では使いません。 */
  case Returned extends Handoff(Performative.Request)

  def to(receiver: AgentId, conversation: ConversationId): AclMessage =
    AclMessage(performative, Seq(receiver), HandoffContent.write(this)).copy(
      protocol = Handoff.Protocol,
      conversationId = conversation
    )
}

private[wasm] object Handoff {
  val Protocol = "wasm-mobility-1"

  def isPartOf(message: AclMessage): Boolean =
    message.protocol.equalsIgnoreCase(Protocol)

  def read(message: AclMessage): Option[Handoff] =
    message.performative match {
      // AMS が作る FAILURE は、内容がプロトコルの形ではありません
      case Performative.Failure =>
        Some(
          Failed(HandoffContent.reason(message).getOrElse(Reason.Unreachable))
        )
      case Performative.Refuse =>
        Some(
          Refused(HandoffContent.reason(message).getOrElse(Reason.NotAllowed))
        )
      case Performative.NotUnderstood => Some(Refused(Reason.Unsupported))
      case _                          => HandoffContent.read(message)
    }
}

/** 移動できない理由の語です。 */
private[jade] opaque type Reason <: String = String

private[jade] object Reason {
  def apply(word: String): Reason =
    word

  val NotAllowed: Reason = "not-allowed"
  val Unsupported: Reason = "unsupported"
  val NotPermitted: Reason = "not-permitted"
  val TooLarge: Reason = "too-large"
  val Busy: Reason = "busy"
  val AlreadyPresent: Reason = "already-present"
  val BadCode: Reason = "bad-code"
  val BadData: Reason = "bad-data"
  val UnknownConversation: Reason = "unknown-conversation"
  val Timeout: Reason = "timeout"
  val Unreachable: Reason = "unreachable"

  /** 移動を終える前に、移動元のプロセスが落ちました。 */
  val Interrupted: Reason = "interrupted"
}

/** 移動しても変わらない、エージェントの ID です。 */
private[wasm] opaque type Identity <: String = String

private[wasm] object Identity {
  def apply(value: String): Identity =
    value
}
