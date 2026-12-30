package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.wasm.common.AgentKind
import io.github.kijuky.jade.wasm.common.Need
import scodec.bits.ByteVector

import java.time.Instant

/** プロセスが落ちても続けられるように残す、エージェント 1 つ分の内容です。
  *
  * @param origin 最後に移ってきたときの、移動元です。このホストで起動したものなら `None` です
  * @param aborted このエージェントがやめた移動の会話です
  * @param alarm モジュールのタイマーの時刻です
  */
private[wasm] final case class Record(
    identity: Identity,
    name: LocalName,
    kind: AgentKind,
    needs: Seq[Need],
    origin: Option[AgentId],
    stage: Stage,
    held: Seq[AclMessage],
    visits: Map[ConversationId, String],
    aborted: Set[ConversationId],
    alarm: Option[Instant]
)

/** 残しておく、移動の段階です。`data` は、モジュールの `save` が渡した状態です。
  *
  * どの段階でも、エージェントを動かしてよいのは、移動元と移動先のどちらか一方だけです。移動元が [[Gone]] を残した時点で、移動先に移ります。
  */
private[wasm] enum Stage {

  /** ここで動いています。 */
  case Staying(data: ByteVector)

  /** 移動しようとしています。まだ、ここで動くエージェントです。 */
  case Leaving(data: ByteVector, conversation: ConversationId, dock: AgentId)

  /** 同じプラットフォームのほかのコンテナーに運ばれています。移動元と移動先の両方が残します。
    *
    * どちらが本人かは、プラットフォームの中で 1 つしか使えない名前で決めます。
    */
  case Crossing(data: ByteVector)

  /** 本人は、もうここにいません。 */
  case Gone(conversation: ConversationId, to: AgentId, confirmed: Boolean)

  /** 本人が移ってくるのを待っています。 */
  case Awaited(
      data: ByteVector,
      conversation: ConversationId,
      from: AgentId,
      before: Option[Gone]
  )
}

private[mobility] object Stage {
  extension (gone: Stage.Gone) {
    def phase: Phase.Gone =
      Phase.Gone(gone.conversation, gone.to, gone.confirmed)
  }

  def of(gone: Phase.Gone): Stage.Gone =
    Stage.Gone(gone.conversation, gone.to, gone.confirmed)
}
