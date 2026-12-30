package io.github.kijuky.jade.wasm.common.runtime

import java.util.concurrent.CompletableFuture
import java.util.concurrent.TimeUnit
import scala.concurrent.blocking
import scala.concurrent.duration.FiniteDuration
import scala.util.control.NonFatal

/** モジュールの呼び出しを、時間の上限を付けて動かします。 */
private[wasm] object Bounded {

  /** 過ぎた後、止まるのを待つ長さです。 */
  private val Grace = 1000L

  /** スレッドのスタックの大きさです。
    *
    * `CallLimit` の上限まで呼び出しが入れ子になっても足りる大きさにします。使った分だけ、メモリを使います。
    */
  private val Stack = 64L * 1024 * 1024

  /** `body` を専用のスレッドで動かし、`within` を過ぎると割り込みます。
    *
    * 深い再帰で使い切るのも、そのスレッドのスタックだけです。
    */
  def run[A](within: FiniteDuration)(body: => A): Either[String, A] = {
    val result = CompletableFuture[Either[String, A]]()
    val ended = CompletableFuture[Unit]()
    val thread =
      Thread.ofPlatform.daemon
        .name("wasm-agent")
        .stackSize(Stack)
        .start(() => {
          val answer = attempt(body)
          ended.complete(())
          result.complete(answer)
        })
    val late: Either[String, A] = Left(s"did not finish within $within")
    result.completeOnTimeout(late, within.toMillis, TimeUnit.MILLISECONDS)
    // 待っている側への割り込みでは、呼び出しを途中でやめません。JADE は、エージェントの状態を変えるときに割り込みます
    val answer = blocking(result.join())
    if (!ended.isDone) {
      thread.interrupt()
      ended.completeOnTimeout((), Grace, TimeUnit.MILLISECONDS).join()
    }
    answer
  }

  private def attempt[A](body: => A): Either[String, A] =
    try Right(body)
    catch {
      case NonFatal(problem)     => Left(problem.toString)
      case _: StackOverflowError => Left("the call stack is exhausted")
    }
}
