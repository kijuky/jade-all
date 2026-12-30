package io.github.kijuky.jade.common.delivery

import io.github.kijuky.jade.common.runtime.Engine

import java.util.concurrent.atomic.AtomicBoolean
import scala.collection.mutable
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Success

/** 送り先ごとの順番を保って、呼び出し元を待たせずに送るためのものです。 */
private[jade] final class Outboxes(engine: Engine) {
  private given ExecutionContext = engine.executionContext

  private val Capacity = 1024

  // 送り先の名前は受信したものから来るので、空いた送り先は残しません
  private val boxes = mutable.HashMap.empty[String, Box]

  private val closed = AtomicBoolean()

  /** `task` の失敗は、`task` の中で扱います。前の task が終わってから始めます。
    *
    * @param dropped 同じ送り先の task が溜まりすぎて受け付けられないときに、理由を受け取ります
    */
  def execute(destination: String, dropped: String => Unit)(
      task: () => Future[Unit]
  ): Unit =
    if (!accept(destination, task)) {
      val reason = s"cannot queue a message to $destination"
      engine.warn(reason)
      dropped(reason)
    }

  /** 送り終えていない task がある送り先の数です。 */
  def destinations: Int = synchronized(boxes.size)

  /** 受け付けた分を送り終えると完了します。 */
  def close(): Future[Unit] = {
    val tails =
      synchronized({
        closed.set(true)
        boxes.values.map(_.tail).toSeq
      })
    // 失敗した task があっても、全部の送り先を待ちます
    val finished =
      tails.map(tail => {
        tail.transform(_ => Success(()))
      })
    Future.sequence(finished).map(_ => ())
  }

  private def accept(destination: String, task: () => Future[Unit]): Boolean =
    synchronized({
      val box = boxes.getOrElse(destination, Box(Future.unit, 0))
      val accepted = !closed.get() && box.waiting < Capacity
      if (accepted) {
        // クリーンアップしてから完了にします
        val next =
          box.tail
            .transformWith(_ => task())
            .transform(result => {
              done(destination)
              result
            })
        boxes.update(destination, Box(next, box.waiting + 1))
      }
      accepted
    })

  private def done(destination: String): Unit =
    synchronized({
      boxes.updateWith(destination)(
        _.filter(_.waiting > 1).map(box => box.copy(waiting = box.waiting - 1))
      )
      ()
    })

  private final case class Box(tail: Future[Unit], waiting: Int)
}
