package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.model.ClassName

import scala.util.Try

/** クラス名を指定して起動できるエージェントです。引数の無いコンストラクターを持つクラスにします。
  *
  * 別のコンテナーや管理画面の create-agent で、このクラスの名前を指定します。
  */
trait PekkoAgentProvider {
  def agent(arguments: Seq[String]): PekkoAgent
}

private[pekko] object PekkoAgentProvider {

  // 型を確かめるまでは、クラスを初期化しません。名前は、ネットワークの向こうから届きます
  def find(
      className: ClassName,
      loader: ClassLoader
  ): Option[Class[? <: PekkoAgentProvider]] = {
    val provider = classOf[PekkoAgentProvider]
    Try(Class.forName(className, false, loader))
      .toOption
      .filter(provider.isAssignableFrom)
      .map(_.asSubclass(provider))
  }
}
