package io.github.kijuky.jade.common.ams

import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.LocalName

import scala.collection.concurrent.TrieMap

/** create-agent で作った、実行環境のエージェントの、クラス名と引数です。
  *
  * そのエージェントを移すか増やすときは、同じクラスと引数で作り直します。中の状態は引き継ぎません。
  *
  * @param provides 実行環境のエージェントのクラスなら `true` です
  */
private[jade] final class Origins(provides: ClassName => Boolean) {
  private val known = TrieMap.empty[String, Origins.Origin]

  /** 実行環境のエージェントのクラスでなければ覚えません。JADE のエージェントは、JADE が移します。 */
  def record(
      localName: LocalName,
      className: ClassName,
      arguments: Seq[String]
  ): Unit = {
    if (provides(className)) {
      val origin = Origins.Origin(className, arguments)
      known.put(AgentName.key(localName), origin)
    }
    ()
  }

  def get(localName: LocalName): Option[Origins.Origin] =
    known.get(AgentName.key(localName))

  def observe(event: PlatformEvent): Unit =
    event match {
      case PlatformEvent.AgentDead(localName) =>
        known.remove(AgentName.key(localName))
        ()
      case _ => ()
    }
}

private[jade] object Origins {
  final case class Origin(className: ClassName, arguments: Seq[String])
}
