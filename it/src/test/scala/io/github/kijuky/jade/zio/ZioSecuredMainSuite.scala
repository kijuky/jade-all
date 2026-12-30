package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.security.Login
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.security.SecuredPlatform
import zio.Duration
import zio.Queue
import zio.Scope
import zio.ZIO

import java.util.concurrent.LinkedBlockingQueue

/** ZIO の JADE-S のメインコンテナーが、参加するコンテナーのユーザーを確かめ、その権限で起動と送信を許します。 */
class ZioSecuredMainSuite extends SecuredPlatform {
  private val any = Endpoint.loopback(Port.Any)

  private def main: ZIO[Scope, Throwable, ZioPlatform] =
    ZioPlatform.main(PlatformName("net"), any, any, Security.none, realm)

  // close は待つので、ZIO のスレッドを止めないように閉じます
  private def member(main: ZioPlatform, login: Login) =
    ZIO.acquireRelease(
      ZIO.fromFuture(_ => {
        PekkoPlatform.join(
          Endpoint.loopback(main.containerPort.getOrElse(Port.Any)),
          any,
          Port.Any,
          Security.none,
          login
        )
      })
    )(found => ZIO.attemptBlocking(found.close()).ignore)

  test("ユーザーを確かめられないコンテナーは、ZIO のメインコンテナーに参加できない") {
    val joined =
      ZioTesting.run(for {
        found <- main
        wrong = bob.copy(credentials = bob.credentials.copy(password = "guess"))
        result <- member(found, wrong).either
      } yield result.isRight)
    assertEquals(joined, false)
  }

  test("コンテナーの所有者に許されたエージェントだけを起動して、送れる") {
    val replies = LinkedBlockingQueue[AclMessage]()
    val result =
      ZioTesting.run(Duration.fromSeconds(60))(
        for {
          found <- main
          alice <- Queue.unbounded[AclMessage]
          friend <- Queue.unbounded[AclMessage]
          _ <- found.spawn(LocalName("alice-1"), ZioTesting.recorder(alice))
          _ <- found.spawn(LocalName("bob-friend"), ZioTesting.recorder(friend))
          joined <- member(found, bob)
          eve <-
            ZIO.fromFuture(_ => {
              joined.spawn(LocalName("eve"), recorder(replies))
            }).either
          messages = greetings(joined, "alice-1", "bob-friend")
          _ <-
            ZIO.fromFuture(_ => {
              joined.spawn(LocalName("bob-1"), sender(messages, replies))
            })
          delivered <- friend.take
          refused <- ZIO.attemptBlocking(next(replies))
          quiet <- alice.poll
        } yield (
          eve.isLeft,
          delivered.content,
          refused.content.contains("NOT AUTHORIZED"),
          quiet.isEmpty
        )
      )
    assertEquals(result, (true, "bob-friend", true, true))
  }
}
