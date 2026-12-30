package io.github.kijuky.jade.common.runtime

import java.util.concurrent.Executors
import java.util.concurrent.TimeUnit
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.Promise
import scala.concurrent.duration.FiniteDuration

/** テストで、jade-common の処理を動かす実行環境です。 */
private[jade] object TestEngine extends Engine {
  private val timer =
    Executors.newSingleThreadScheduledExecutor(task => {
      val thread = Thread(task, "test-engine")
      thread.setDaemon(true)
      thread
    })

  def executionContext: ExecutionContext =
    ExecutionContext.global

  def after[A](delay: FiniteDuration)(task: => Future[A]): Future[A] = {
    val done = Promise[A]()
    timer.schedule(
      (() => done.completeWith(task)): Runnable,
      delay.toMillis,
      TimeUnit.MILLISECONDS
    )
    done.future
  }

  def warn(message: String): Unit = ()
}
