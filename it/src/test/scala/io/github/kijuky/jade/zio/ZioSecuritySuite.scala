package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.Credentials
import io.github.kijuky.jade.common.security.Login
import io.github.kijuky.jade.common.security.Policy
import io.github.kijuky.jade.common.security.Transport
import io.github.kijuky.jade.common.security.crypto.Algorithms
import io.github.kijuky.jade.common.security.crypto.Protection
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.security.SecuredPlatform
import org.apache.pekko.actor.typed.scaladsl.Behaviors
import zio.Queue
import zio.Scope
import zio.ZIO

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.util.Using

/** ZIO のコンテナーが、JADE-S のメインコンテナーに、ユーザーを確かめて参加し、その権限で起動して送ります。 */
class ZioSecuritySuite extends SecuredPlatform {
  private val any = Endpoint.loopback(Port.Any)

  private def member(
      main: PekkoPlatform,
      login: Login
  ): ZIO[Scope, Throwable, ZioPlatform] =
    ZioPlatform.join(
      Endpoint.loopback(ContainerTools.joinPort(main)),
      any,
      any,
      Security.none,
      login
    )

  test("ユーザーを確かめられなければ、参加できない") {
    Using.resource(secured)(main => {
      val wrong =
        Login(
          Credentials(UserName("bob"), "guess"),
          Policy.unrestricted,
          Transport.Unprotected
        )
      val joined = ZioTesting.run(member(main, wrong).either.map(_.isRight))
      assertEquals(joined, false)
    })
  }

  test("コンテナーの所有者に許されたエージェントだけを起動して、送れる") {
    Using.resource(secured)(main => {
      val alice = LinkedBlockingQueue[AclMessage]()
      val friend = LinkedBlockingQueue[AclMessage]()
      ContainerTools.await(main.spawn(LocalName("alice-1"), recorder(alice)))
      ContainerTools.await(
        main.spawn(LocalName("bob-friend"), recorder(friend))
      )
      val messages = greetings(main, "alice-1", "bob-friend")
      // 参加を閉じる前に、届くのを待ちます
      val result =
        ZioTesting.run(
          for {
            zio <- member(main, bob)
            replies <- Queue.unbounded[AclMessage]
            eve <- zio.spawn(LocalName("eve"), ZioTesting.echo("eve")).either
            sender = ZioTesting.sender(messages, Protection.none, replies)
            _ <- zio.spawn(LocalName("bob-1"), sender)
            refused <- replies.take
            delivered <- ZIO.attemptBlocking(next(friend))
          } yield (
            eve.isLeft,
            delivered.content,
            refused.performative,
            refused.content.contains("NOT AUTHORIZED")
          )
        )
      assertEquals(result, (true, "bob-friend", Performative.Failure, true))
      assertEquals(Option(alice.poll(1, TimeUnit.SECONDS)), None)
    })
  }

  test("Pekko のメインコンテナーと、署名して暗号化して往復する") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("net"), port = Port.Any)
      )
    )(main => {
      ContainerTools.await(main.useKeys(Algorithms.standard))
      val here = LinkedBlockingQueue[AclMessage]()
      val there =
        ContainerTools.await(main.spawn(LocalName("here"), recorder(here)))
      val both = Protection(true, true)
      val result =
        ZioTesting.run(for {
          zio <-
            ZioPlatform.join(Endpoint.loopback(ContainerTools.joinPort(main)))
          _ <- zio.useKeys(Algorithms.standard)
          got <- Queue.unbounded[AclMessage]
          replies <- Queue.unbounded[AclMessage]
          receiver <- zio.spawn(LocalName("receiver"), ZioTesting.recorder(got))
          _ <-
            ZIO.fromFuture(_ => {
              main.spawn(
                LocalName("first"),
                sender(Seq(secret(receiver)), both)
              )
            })
          fromPekko <- got.take
          toPekko = ZioTesting.sender(Seq(secret(there)), both, replies)
          _ <- zio.spawn(LocalName("second"), toPekko)
          fromZio <- ZIO.attemptBlocking(next(here))
        } yield Seq(fromPekko, fromZio).map(opened))
      assertEquals(
        result,
        Seq(("ひみつ", Some("first@net"), true), ("ひみつ", Some("second@net"), true))
      )
    })
  }

  private def secret(to: AgentId) =
    AclMessage(Performative.Inform, Seq(to), "ひみつ")

  private def sender(messages: Seq[AclMessage], protection: Protection) =
    PekkoAgent(context => {
      messages.foreach(context.send(_, protection))
      Behaviors.ignore[AclMessage]
    })

  private def opened(message: AclMessage) =
    (message.content, Protection.signer(message), Protection.encrypted(message))
}
