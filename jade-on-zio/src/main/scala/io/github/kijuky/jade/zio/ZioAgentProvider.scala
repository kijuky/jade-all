package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.model.ClassName

import scala.util.Try

/** クラス名を指定して起動できるエージェントです。引数の無いコンストラクターを持つクラスにします。
  *
  * JADE の管理画面や、ほかのエージェントの create-agent で、このクラスの名前を指定します。
  */
trait ZioAgentProvider {
  def agent(arguments: Seq[String]): ZioAgent
}

private[zio] object ZioAgentProvider {

  /** `className` が、このトレイトを実装したクラスなら `true` です。クラスは初期化しません。 */
  def provides(className: ClassName, loader: ClassLoader): Boolean =
    Try(Class.forName(className, false, loader))
      .filter(classOf[ZioAgentProvider].isAssignableFrom)
      .isSuccess

  // 型を確かめるまでは、クラスを初期化しません。名前は、ネットワークの向こうから届きます
  def create(
      className: ClassName,
      arguments: Seq[String],
      loader: ClassLoader
  ): Option[ZioAgent] = {
    val provider = classOf[ZioAgentProvider]
    Try(Class.forName(className, false, loader))
      .filter(provider.isAssignableFrom)
      .flatMap(found => {
        Try(found.asSubclass(provider).getDeclaredConstructor().newInstance())
      })
      .map(_.agent(arguments))
      .toOption
  }
}
