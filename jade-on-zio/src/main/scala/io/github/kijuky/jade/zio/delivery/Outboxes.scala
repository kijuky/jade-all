package io.github.kijuky.jade.zio.delivery

import zio.Promise
import zio.Ref
import zio.Scope
import zio.UIO
import zio.ZIO

/** 宛先ごとの送信の列です。同じ相手への送信は、順番を保ちます。相手が違えば、同時に送ります。
  *
  * 送るファイバーは `scope` に結び、`scope` を閉じると止まります。
  */
private[zio] final class Outboxes private (
    // 宛先の名前は受信したものから来るので、空いた宛先は残しません
    boxes: Ref[Map[String, Outboxes.Box]],
    scope: Scope
) {

  /** `key` の列の後ろに `task` を足します。
    *
    * @param dropped 同じ宛先の task が溜まりすぎて受け付けられないときに、理由を受け取ります
    */
  def execute(key: String, dropped: String => UIO[Unit])(
      task: UIO[Unit]
  ): UIO[Unit] =
    Promise
      .make[Nothing, Unit]
      .flatMap(done => {
        // 列に足してから送り始めるまでは、中断させません
        boxes
          .modify(add(_, key, done))
          .flatMap(
            _.fold(dropped(s"cannot queue a message to $key"))(before => {
              val send =
                (ZIO.foreachDiscard(before)(_.await) *> task)
                  .ensuring(finished(key) *> done.succeed(()))
              send.interruptible.forkIn(scope).unit
            })
          )
          .uninterruptible
      })

  /** 送り終えていない task がある宛先の数です。 */
  def destinations: UIO[Int] = boxes.modify(all => (all.size, all))

  // 受け付けなければ None です。受け付ければ、前の task の完了を返します
  private def add(
      all: Map[String, Outboxes.Box],
      key: String,
      done: Promise[Nothing, Unit]
  ): (
      Option[Option[Promise[Nothing, Unit]]],
      Map[String, Outboxes.Box]
  ) = {
    val box = all.get(key)
    val waiting = box.fold(0)(_.waiting)
    if (waiting >= Outboxes.Capacity) (None, all)
    else
      (
        Some(box.map(_.tail)),
        all.updated(key, Outboxes.Box(done, waiting + 1))
      )
  }

  private def finished(key: String): UIO[Unit] =
    boxes.update(
      _.updatedWith(key)(
        _.filter(_.waiting > 1).map(box => box.copy(waiting = box.waiting - 1))
      )
    )
}

private[zio] object Outboxes {
  private val Capacity = 1024

  private final case class Box(tail: Promise[Nothing, Unit], waiting: Int)

  def make(scope: Scope): UIO[Outboxes] =
    Ref
      .make(Map.empty[String, Box])
      .map(boxes => Outboxes(boxes, scope))
}
