package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.wasm.common.mobility.Landing
import jade.core.mobility.AgentMobilityService
import scodec.bits.ByteVector

import java.io.InvalidObjectException
import java.util.concurrent.atomic.AtomicBoolean

/** JADE の AgentMobility サービスが運ぶ、エージェントの代わりのオブジェクトです。
  *
  * JADE は、エージェントを Java のシリアライズ形式で運びます。モジュールのインスタンスはシリアライズできないので、代わりにこれを書き、移動先で読むときに、エージェントを作り直します。
  *
  * @param container 移動先のコンテナーです
  * @param platform このプラットフォームです
  * @param name 移動先での名前です
  * @param copy 移動ではなく、クローンかどうかです
  * @param luggage jade-on-blood と同じ形の、エージェントの中身です
  */
@SerialVersionUID(1)
private final class Traveler(
    container: String,
    platform: String,
    name: String,
    copy: Boolean,
    luggage: Array[Byte]
) extends Serializable {
  // 移動元は、例外を受け取ると、元の場所で続けます
  private def readResolve(): Object =
    Site
      .find(container, platform)
      .toRight(s"no dock in $container")
      .flatMap(_.receive(LocalName(name), copy, ByteVector.view(luggage)))
      .fold(problem => throw InvalidObjectException(problem), identity)
}

/** ほかのコンテナーから運ばれてきたエージェントです。 */
private final class LandedAgent(landing: Landing)
    extends AutomatonAgent(_ => landing.claim()) {
  private val begun = AtomicBoolean()

  def hasBegun: Boolean = begun.get()

  override private[wasm] def onSetup(): Unit = {
    begun.set(true)
  }

  // JADE は、移ってくる途中のエージェントだけを動かし始めます
  override def getState: Int =
    if (hasBegun) super.getState else AgentMobilityService.AP_TRANSIT
}
