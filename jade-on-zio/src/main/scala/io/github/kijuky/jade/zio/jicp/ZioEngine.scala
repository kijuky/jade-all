package io.github.kijuky.jade.zio.jicp

import io.github.kijuky.jade.common.runtime.Engine
import zio.Duration
import zio.Runtime
import zio.Task
import zio.UIO
import zio.Unsafe
import zio.ZIO

import java.util.concurrent.Executors
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.duration.FiniteDuration

/** ZIO の上で、jade-common の `Future` で書いた処理を動かします。 */
private[zio] final class ZioEngine(runtime: Runtime[Any]) extends Engine {

  // jade-common の処理は、コマンドの返事を待って止まることがあるので、ZIO のスレッドでなく仮想スレッドで動かします
  val executionContext: ExecutionContext =
    ZioEngine.virtualThreads

  def after[A](delay: FiniteDuration)(task: => Future[A]): Future[A] =
    future(ZIO.fromFuture(_ => task).delay(Duration.fromScala(delay)))

  def warn(message: String): Unit = {
    future(ZIO.logWarning(message))
    ()
  }

  /** `effect` を始め、終わると完了する `Future` を返します。 */
  def future[A](effect: Task[A]): Future[A] =
    Unsafe.unsafely(runtime.unsafe.runToFuture(effect))

  /** `effect` を、終わるまで待って動かします。短い処理だけに使います。 */
  def now[A](effect: Task[A]): A =
    Unsafe.unsafely(runtime.unsafe.run(effect).getOrThrowFiberFailure())
}

private[zio] object ZioEngine {

  /** 今のファイバーのランタイムで作ります。 */
  private val virtualThreads: ExecutionContext =
    ExecutionContext.fromExecutor(Executors.newVirtualThreadPerTaskExecutor())

  def make: UIO[ZioEngine] =
    ZIO.runtime[Any].map(runtime => ZioEngine(runtime))
}
