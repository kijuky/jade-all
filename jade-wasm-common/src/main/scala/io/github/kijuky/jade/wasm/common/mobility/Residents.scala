package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.LocalName

import scala.collection.concurrent.TrieMap

/** このプラットフォームに居る、WASM のエージェントのレジストリです。 */
private[wasm] final class Residents {
  private val present = TrieMap.empty[Identity, Residents.Presence]
  private val returning = TrieMap.empty[ConversationId, Arrival]

  def find(identity: Identity): Option[Residents.Presence] =
    present.get(identity)

  /** 動いているか、動き出すのを待っているエージェントの数です。 */
  def count: Int =
    present.values.count(!_.away)

  def arrived(identity: Identity, name: LocalName): Unit = {
    present.put(identity, Residents.Presence(name, false))
  }

  /** 移動して、転送だけが残りました。 */
  def left(identity: Identity, name: LocalName): Unit = {
    present.put(identity, Residents.Presence(name, true))
  }

  def ended(identity: Identity): Unit = {
    present.remove(identity)
  }

  /** 戻ってきたエージェントを、転送エージェントに渡します。 */
  def offer(arrival: Arrival): Unit = {
    returning.put(arrival.conversation, arrival)
  }

  def take(conversation: ConversationId): Option[Arrival] =
    returning.remove(conversation)
}

private[wasm] object Residents {

  /** @param away 転送だけをしているかどうかです */
  final case class Presence(name: LocalName, away: Boolean)
}
