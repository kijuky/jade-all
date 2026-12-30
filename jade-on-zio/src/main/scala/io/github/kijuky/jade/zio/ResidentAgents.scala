package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.local.IntraPlatform
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.local.PlatformKeys
import io.github.kijuky.jade.common.local.Registration
import io.github.kijuky.jade.common.local.Topics
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Topic
import zio.Promise
import zio.Scope
import zio.Task
import zio.UIO
import zio.ZIO

/** このコンテナーのエージェントの起動と終了、トピックの登録を扱い、ほかのコンテナーに通知します。
  *
  * @param topics トピックの登録の表です。ほかのコンテナーから届く登録も、同じ表に入ります
  * @param scope エージェントのファイバーを結ぶ `Scope` です
  */
private[zio] final class ResidentAgents(
    residents: Residents,
    topics: Topics,
    intra: Option[IntraPlatform],
    keys: PlatformKeys,
    sending: Sending,
    observer: Observer,
    scope: Scope
) {

  /** `localName` で `agent` を起動します。名前が使われていれば失敗します。 */
  def spawn(localName: LocalName, id: AgentId, agent: ZioAgent): Task[Unit] =
    for {
      _ <-
        ZIO.when(localName.isEmpty)(
          ZIO.fail(IllegalArgumentException("the agent name is empty"))
        )
      mailbox <- Mailbox.make
      stop <- Promise.make[Nothing, Unit]
      resident = Resident(localName, mailbox, stop)
      claimed <- residents.claim(localName, resident)
      _ <-
        ZIO.unless(claimed)(
          ZIO.fail(IllegalArgumentException(s"$localName is already used"))
        )
      _ <- started(id).tapError(_ => residents.release(localName, resident))
      // 鍵の証明に失敗したら、メインに登録した名前も返します
      _ <-
        ZIO
          .fromFuture(_ => keys.registered(localName))
          .tapError(_ => stopped(id) *> residents.release(localName, resident))
      _ <- observer.born(localName, intra.map(_.name))
      context =
        AgentContext(id, mailbox, sending.from(id), subscribe(id), observer)
      _ <-
        ZIO
          .scoped(agent.run(context))
          .raceFirst(stop.await)
          .tapErrorCause(ZIO.logErrorCause(s"agent ${id.name} failed", _))
          // 名前を空けた後だと、同じ名前で起動し直したエージェントの登録まで外してしまいます
          .ensuring(
            unsubscribe(localName) *> residents.release(localName, resident) *>
              stopped(id)
          )
          .forkIn(scope)
    } yield ()

  private def started(id: AgentId): Task[Unit] =
    intra.fold(ZIO.unit)(found => ZIO.fromFuture(_ => found.started(id)))

  private def stopped(id: AgentId): UIO[Unit] =
    observer.publish(PlatformEvent.AgentDead(id.localName)) *>
      ZIO.succeed(intra.foreach(_.stopped(id)))

  private def subscribe(
      agent: AgentId
  )(topic: AgentId, registered: Boolean): Task[Unit] =
    if (Topic.isTopic(topic)) {
      val registration = Registration(agent, topic.localName)
      ZIO.succeed(topics.change(registration, registered)) *>
        intra.fold(ZIO.unit)(found => {
          ZIO.fromFuture(_ => found.subscription(registration, registered))
        })
    } else
      ZIO.fail(IllegalArgumentException(s"${topic.name} is not a topic"))

  // 応答しないコンテナーがあっても終了できるように、通知は待ちません
  private def unsubscribe(localName: LocalName): UIO[Unit] =
    ZIO.succeed(
      topics
        .forget(localName)
        .foreach(registration => {
          intra.foreach(_.subscription(registration, false))
        })
    )
}
