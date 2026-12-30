package io.github.kijuky.jade.pekko.security

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.Credentials
import io.github.kijuky.jade.common.security.Login
import io.github.kijuky.jade.common.security.Policy
import io.github.kijuky.jade.common.security.Transport
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeEchoAgent
import io.github.kijuky.jade.pekko.interop.JadeProcesses

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.util.Try
import scala.util.Using

/** ユーザーを確かめて、権限を確かめるプラットフォームです。 */
class SecuritySuite extends SecuredPlatform {

  test("ユーザーを確かめられないコンテナーは参加できない") {
    Using.resource(secured)(main => {
      val wrong =
        Login(
          Credentials(UserName("bob"), "guess"),
          Policy.unrestricted,
          Transport.Unprotected
        )
      assert(Try(join(main, wrong)).isFailure)
      val anonymous =
        Try(
          ContainerTools.await(
            PekkoPlatform.join(Endpoint.loopback(ContainerTools.joinPort(main)))
          )
        )
      assert(anonymous.isFailure)
    })
  }

  test("ユーザーを名乗らない JADE のコンテナーには、JADE が分かる形で拒否する") {
    Using.resource(secured)(main => {
      val jade =
        JadeProcesses.startJadeContainer(
          ContainerTools.joinPort(main),
          s"echo:${classOf[JadeEchoAgent].getName}"
        )
      Using.resource(JadeProcesses.jadeResource(jade))(_ => {
        assert(jade.waitFor(30, TimeUnit.SECONDS), "JADE is still running")
      })
      val output = JadeProcesses.outputs().mkString
      assert(
        output.contains("Authentication or authorization failure"),
        output
      )
    })
  }

  test("コンテナーの所有者に許されたエージェントだけを起動して、送れる") {
    Using.resource(secured)(main => {
      val alice = LinkedBlockingQueue[AclMessage]()
      val friend = LinkedBlockingQueue[AclMessage]()
      val replies = LinkedBlockingQueue[AclMessage]()
      ContainerTools.await(main.spawn(LocalName("alice-1"), recorder(alice)))
      ContainerTools.await(
        main.spawn(LocalName("bob-friend"), recorder(friend))
      )
      Using.resource(join(main, bob))(member => {
        val idle = LinkedBlockingQueue[AclMessage]()
        assert(
          Try(
            ContainerTools.await(member.spawn(LocalName("eve"), recorder(idle)))
          ).isFailure
        )
        val messages = greetings(main, "alice-1", "bob-friend")
        ContainerTools.await(
          member.spawn(LocalName("bob-1"), sender(messages, replies))
        )
        assertEquals(next(friend).content, "bob-friend")
        val refused = next(replies)
        assertEquals(refused.performative, Performative.Failure)
        assert(refused.content.contains("NOT AUTHORIZED"), refused.content)
        assertEquals(Option(alice.poll(1, TimeUnit.SECONDS)), None)
      })
    })
  }

  test("AMS への依頼は、依頼したユーザーの権限で決まる") {
    Using.resource(secured)(main => {
      val quiet = LinkedBlockingQueue[AclMessage]()
      val replies = LinkedBlockingQueue[AclMessage]()
      ContainerTools.await(main.spawn(LocalName("alice-1"), recorder(quiet)))
      ContainerTools.await(main.spawn(LocalName("bob-victim"), recorder(quiet)))
      Using.resource(join(main, bob))(member => {
        val messages = Seq(kill(main, "alice-1"), kill(main, "bob-victim"))
        ContainerTools.await(
          member.spawn(LocalName("bob-1"), sender(messages, replies))
        )
        val answers = Seq(next(replies), next(replies))
        assertEquals(
          answers.map(_.performative).toSet,
          Set(Performative.Failure, Performative.Inform)
        )
        assert(
          answers.exists(_.content.contains("unauthorised")),
          answers.map(_.content).mkString("\n")
        )
      })
    })
  }

  test("コンテナー固有の方針は、そのコンテナーの中だけで効く") {
    Using.resource(secured)(main => {
      val replies = LinkedBlockingQueue[AclMessage]()
      // このコンテナーでは、bob-ok にだけ送れます
      val narrow =
        Policy
          .parse(
            "grant principal jade.security.Name \"bob\" { " +
              "permission jade.security.MessagePermission " +
              "\"agent-name=bob-ok@*\", \"send-to\"; };"
          )
          .fold(sys.error, identity)
      val got = LinkedBlockingQueue[AclMessage]()
      ContainerTools.await(main.spawn(LocalName("bob-ok"), recorder(got)))
      ContainerTools.await(main.spawn(LocalName("bob-other"), recorder(got)))
      val login =
        Login(
          Credentials(UserName("bob"), "bob-secret"),
          narrow,
          Transport.Unprotected
        )
      Using.resource(join(main, login))(member => {
        val messages = greetings(main, "bob-other", "bob-ok")
        ContainerTools.await(
          member.spawn(LocalName("bob-1"), sender(messages, replies))
        )
        assertEquals(next(got).content, "bob-ok")
        assertEquals(next(replies).performative, Performative.Failure)
      })
    })
  }
}
