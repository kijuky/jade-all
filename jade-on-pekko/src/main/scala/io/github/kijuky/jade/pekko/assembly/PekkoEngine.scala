package io.github.kijuky.jade.pekko.assembly

import io.github.kijuky.jade.common.runtime.Engine
import org.apache.pekko.actor.typed.ActorSystem
import org.apache.pekko.pattern

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.duration.FiniteDuration

/** `ActorSystem` の上で、jade-common の処理を動かします。 */
private[pekko] final class PekkoEngine(system: ActorSystem[?]) extends Engine {

  def executionContext: ExecutionContext =
    system.executionContext

  def after[A](delay: FiniteDuration)(task: => Future[A]): Future[A] =
    pattern.after(delay, system.classicSystem.scheduler)(task)(using
      system.executionContext
    )

  def warn(message: String): Unit = {
    system.log.warn(message)
  }
}
