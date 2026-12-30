package io.github.kijuky.jade.common.runtime

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.duration.FiniteDuration

/** jade-common の `Future` で書いた処理を動かす、実行環境の部品です。jade-on-pekko や jade-on-zio が作って渡します。 */
private[jade] trait Engine {

  def executionContext: ExecutionContext

  /** `delay` の後に、`task` を始めます。 */
  def after[A](delay: FiniteDuration)(task: => Future[A]): Future[A]

  /** 処理を止めない問題をログに出力します。 */
  def warn(message: String): Unit
}
