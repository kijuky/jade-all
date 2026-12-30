package io.github.kijuky.jade.wasm.common

import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.wasm.common.mobility.Automaton
import io.github.kijuky.jade.wasm.common.mobility.Dock
import io.github.kijuky.jade.wasm.common.mobility.Identity
import io.github.kijuky.jade.wasm.common.mobility.Journal
import io.github.kijuky.jade.wasm.common.mobility.Landing
import io.github.kijuky.jade.wasm.common.mobility.Resident
import io.github.kijuky.jade.wasm.common.mobility.Residents
import io.github.kijuky.jade.wasm.common.runtime.WasmRuntime
import scodec.bits.ByteVector

import java.nio.charset.StandardCharsets
import java.time.Clock
import java.time.Instant
import java.util.UUID
import scala.collection.concurrent.TrieMap

/** WASM のエージェントを動かす、プラットフォームごとの設定とレジストリです。
  *
  * 1 つのプラットフォームの受け入れエージェントとエージェントには、同じ `WasmHost` を渡します。戻ってきたエージェントを、元の名前に戻すためです。
  *
  * @param admission 移動してくるエージェントのうち、受け入れるものです
  * @param store エージェントを残しておく場所です。プロセスが落ちた後、同じ場所を渡して起動し直すと、受け入れエージェントが、続きから起動します。無ければ残しません
  */
final class WasmHost private (
    val runtime: WasmRuntime,
    val admission: Admission,
    val limits: Limits,
    store: Option[AgentStore]
)(using private[wasm] val clock: Clock)
    extends AutoCloseable {

  /** エージェントを残さないホストです。プロセスが落ちると、そこにいたエージェントは失われます。 */
  def this(runtime: WasmRuntime, admission: Admission, limits: Limits)(using
      clock: Clock
  ) =
    this(runtime, admission, limits, None)

  /** エージェントを `store` に残すホストです。 */
  def this(
      runtime: WasmRuntime,
      admission: Admission,
      limits: Limits,
      store: AgentStore
  )(using clock: Clock) =
    this(runtime, admission, limits, Some(store))

  private[wasm] val journal = Journal(store)

  /** エージェントを残したまま、動かすのをやめます。プラットフォームを止めて、後で続けるときに、先に呼びます。
    *
    * 呼ばずにプラットフォームを止めると、動いていたエージェントは、ふつうのエージェントと同じく終わります。
    */
  override def close(): Unit = {
    journal.close()
  }

  private[wasm] val residents = Residents()

  /** 同じプラットフォームのほかのコンテナーから来て、まだ動き始めていないエージェントです。 */
  private[wasm] val landings = TrieMap.empty[Identity, Landing]

  private val codes = TrieMap.empty[CodeHash, AgentCode]

  private val located = TrieMap.empty[String, Seq[TransportAddress]]

  // 移動で届いたモジュールです。宣言は相手が書いたものなので、バイト列だけを持ちます
  private val received = TrieMap.empty[CodeHash, ByteVector]

  /** モジュールを、前もって持っておきます。種類の名前で起動でき、移動のときには送ってもらいません。 */
  def add(code: AgentCode): Unit = {
    codes.put(code.kind.hash, code)
  }

  /** `platform` の場所です。`@platform` のように相手を絞った権限で送るときは、モジュールの書いたアドレスの代わりに、これを使います。 */
  def locate(platform: PlatformName, addresses: TransportAddress*): Unit = {
    located.put(AgentName.key(platform), addresses)
  }

  /** [[add]] したか、このホストで起動したモジュールです。 */
  private[jade] def find(kind: AgentKind): Option[AgentCode] =
    codes.get(kind.hash)

  private[wasm] def bytesOf(hash: CodeHash): Option[ByteVector] =
    codes
      .get(hash)
      .map(_.bytes)
      .orElse(received.get(hash))
      .orElse(journal.codeOf(hash))

  private[wasm] def keep(code: AgentCode): Unit = {
    received.put(code.kind.hash, code.bytes)
  }

  /** `code` のエージェントを、`id` で新しく作ります。自分で起動するものなので、宣言した権限をすべて渡します。
    *
    * `arguments` は、改行でつないで、モジュールの `start` に渡します。
    */
  private[jade] def agent(
      id: AgentId,
      code: AgentCode,
      arguments: Seq[String]
  ): Either[String, Automaton] =
    load(code, id, code.needs.map(_.permission)).map(guest => {
      add(code)
      val joined =
        arguments.mkString("\n").getBytes(StandardCharsets.UTF_8)
      Resident.fresh(this, id, code, guest, ByteVector.view(joined))
    })

  /** 受け入れエージェントです。
    *
    * @param id 受け入れエージェントの ID です
    * @param agentId このプラットフォームのエージェントの ID を作ります
    */
  private[jade] def dock(
      id: AgentId,
      agentId: LocalName => AgentId
  ): Automaton =
    Dock(this, id, agentId, Map.empty)

  private[wasm] def load(
      code: AgentCode,
      id: AgentId,
      permissions: Seq[Permission]
  ): Either[String, Guest] = {
    val reach =
      Reach(
        id,
        permissions,
        platform => located.getOrElse(AgentName.key(platform), Nil)
      )
    Guest.load(runtime, code.bytes, reach, limits)(using clock)
  }

  /** いま頼んだことの答えを待つ期限です。 */
  private[wasm] def deadline: Instant =
    clock.instant.plusMillis(limits.answer.toMillis)

  private[wasm] def newConversation(): ConversationId =
    ConversationId(UUID.randomUUID().toString)

  private[wasm] def newIdentity(): Identity =
    Identity(UUID.randomUUID().toString)
}
