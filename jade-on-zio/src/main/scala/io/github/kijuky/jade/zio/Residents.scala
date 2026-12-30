package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.model.LocalName
import zio.Promise
import zio.UIO
import zio.ZIO
import zio.stm.STM
import zio.stm.TMap

/** このプラットフォームで動いているエージェントです。
  *
  * @param localName 起動したときの名前です。大文字と小文字も、そのまま持ちます
  * @param stop 完了すると、エージェントのファイバーを止めます
  */
private[zio] final case class Resident(
    localName: LocalName,
    mailbox: Mailbox,
    stop: Promise[Nothing, Unit]
)

/** 名前からエージェントを引く表です。JADE と同じく、名前の大文字と小文字は区別しません。 */
private[zio] final class Residents private (
    entries: TMap[String, Resident]
) {

  def find(name: LocalName): UIO[Option[Resident]] =
    entries.get(Residents.key(name)).commit

  /** 名前が空いていれば登録して `true` です。 */
  def claim(name: LocalName, resident: Resident): UIO[Boolean] =
    entries
      .contains(Residents.key(name))
      .flatMap(taken => {
        if (taken) STM.succeed(false)
        else entries.put(Residents.key(name), resident).as(true)
      })
      .commit

  /** 登録が `resident` のままなら外します。同じ名前で起動し直したエージェントは外しません。 */
  def release(name: LocalName, resident: Resident): UIO[Unit] =
    entries
      .get(Residents.key(name))
      .flatMap(found => {
        STM.when(found.contains(resident))(entries.delete(Residents.key(name)))
      })
      .unit
      .commit

  def names: UIO[Seq[String]] =
    entries.values.map(_.map(_.localName.toString)).commit

  /** すべてのエージェントを止めます。 */
  def stopAll: UIO[Unit] =
    entries.values.commit.flatMap(ZIO.foreachDiscard(_)(_.stop.succeed(())))
}

private[zio] object Residents {

  def make: UIO[Residents] =
    TMap.empty[String, Resident].commit.map(entries => Residents(entries))

  private def key(name: LocalName): String =
    name.toLowerCase
}
