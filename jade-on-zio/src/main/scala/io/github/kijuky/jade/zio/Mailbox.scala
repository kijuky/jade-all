package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.model.AclMessage
import zio.Chunk
import zio.Duration
import zio.UIO
import zio.ZIO
import zio.stm.STM
import zio.stm.TPromise
import zio.stm.TRef
import zio.stm.USTM

/** エージェントのメールボックスです。条件に合うメッセージだけを取り出せます（選択受信）。
  *
  * 合うメッセージが無ければ、STM の `retry` で、メッセージが増えるまで待ちます。中断しているあいだは、何も取り出せません。
  */
private[zio] final class Mailbox private (
    messages: TRef[Chunk[AclMessage]],
    paused: TRef[Boolean]
) {

  def offer(message: AclMessage): UIO[Unit] =
    messages.update(_ :+ message).commit

  /** `template` に合う最初のメッセージを取り出します。無ければ、届くまで待ちます。 */
  def take(template: MessageTemplate): UIO[AclMessage] =
    first(template).commit

  /** `within` のあいだ待っても届かなければ、`None` です。 */
  def take(
      template: MessageTemplate,
      within: Duration
  ): UIO[Option[AclMessage]] =
    TPromise
      .make[Nothing, Unit]
      .commit
      .flatMap(expired => {
        val received =
          first(template).asSome.orElse(expired.await.as(None))
        ZIO.scoped(
          expired.succeed(()).commit.delay(within).forkScoped *>
            received.commit
        )
      })

  /** 待たずに取り出します。合うメッセージが無ければ `None` です。 */
  def poll(template: MessageTemplate): UIO[Option[AclMessage]] =
    first(template).asSome.orElse(STM.none).commit

  /** `on` なら中断し、取り出しを止めます。届いたメッセージは、再開するまで取っておきます。 */
  def pause(on: Boolean): UIO[Unit] =
    paused.set(on).commit

  /** まだ取り出していないメッセージの数です。 */
  def size: UIO[Int] =
    messages.modify(all => (all.size, all)).commit

  private def first(template: MessageTemplate): USTM[AclMessage] =
    paused.modify(on => (on, on)).flatMap(on => STM.check(!on)) *> messages
      .modify(all => {
        val at = all.indexWhere(template.matches)
        if (at < 0) (None, all) else (Some(all(at)), all.patch(at, Nil, 1))
      })
      .someOrElseSTM(STM.retry)
}

private[zio] object Mailbox {

  def make: UIO[Mailbox] =
    TRef
      .make(Chunk.empty[AclMessage])
      .zip(TRef.make(false))
      .commit
      .map((messages, paused) => Mailbox(messages, paused))
}
