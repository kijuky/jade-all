package io.github.kijuky.jade.common.concurrent

import java.util.concurrent.atomic.AtomicReference
import scala.annotation.tailrec
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Failure
import scala.util.Success
import scala.util.Try

/** `made` ができあがるまで処理を溜め、できあがると、来た順に渡します。
  *
  * `made.foreach` では順番を保てません。`Future` は、完了を待つ処理を、後に足したものから呼ぶことがあります。
  */
private[jade] final class Gate[A](made: Future[A]) {
  // 溜めた分を渡し終えるか、`made` が失敗すると None になり、その後は溜めません
  private val waiting = AtomicReference(Option(Vector.empty[A => Unit]))

  made.onComplete({
    case Success(value) => drain(value)
    case Failure(_)     => waiting.set(None)
  })(using ExecutionContext.parasitic)

  /** `task` に、できあがったものを渡します。溜めた分を渡し終えた後は、呼んだスレッドでそのまま実行します。
    *
    * `made` が失敗すれば、`task` は捨てます。
    */
  def pass(task: A => Unit): Unit = {
    val open = waiting.getAndUpdate(_.map(_ :+ task)).isEmpty
    if (open) {
      made.value.flatMap(_.toOption).foreach(run(task, _))
    }
  }

  // 渡している間に来たものは、後ろに溜まるので、溜めた分を追い越しません
  @tailrec
  private def drain(value: A): Unit = {
    val tasks =
      waiting
        .getAndUpdate(_.filter(_.nonEmpty).map(_ => Vector.empty))
        .getOrElse(Vector.empty)
    if (tasks.nonEmpty) {
      tasks.foreach(run(_, value))
      drain(value)
    }
  }

  // 1 つの失敗で、後ろの処理を止めません
  private def run(task: A => Unit, value: A): Unit =
    Try(task(value)).failed.foreach(ExecutionContext.defaultReporter)
}
