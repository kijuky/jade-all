package io.github.kijuky.jade.pekko.security

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.Credentials
import io.github.kijuky.jade.common.security.Login
import io.github.kijuky.jade.common.security.Policy
import io.github.kijuky.jade.common.security.Realm
import io.github.kijuky.jade.common.security.Transport
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit

/** ユーザーと権限を確かめるプラットフォームのテストのユーティリティです。 */
trait SecuredPlatform extends munit.FunSuite {

  // alice はプラットフォームの所有者で、bob はコンテナーと bob- で始まるエージェントだけを持てます
  protected val policy: Policy =
    Policy
      .parse(
        """
          |grant principal jade.security.Name "alice" {
          |  permission jade.security.PlatformPermission "", "create,kill";
          |  permission jade.security.ContainerPermission "", "create,kill";
          |  permission jade.security.AgentPermission "", "create,kill,suspend,resume";
          |  permission jade.security.AMSPermission "", "register,deregister,modify";
          |  permission jade.security.MessagePermission "", "send-to";
          |};
          |grant principal jade.security.Name "bob" {
          |  permission jade.security.ContainerPermission "container-owner=bob", "create";
          |  permission jade.security.AgentPermission "agent-name=bob-*", "create,kill";
          |  permission jade.security.AMSPermission "agent-owner=bob", "register";
          |  permission jade.security.MessagePermission "agent-name=bob-*", "send-to";
          |  permission jade.security.MessagePermission "agent-name=ams@*", "send-to";
          |};
          |""".stripMargin
      )
      .fold(sys.error, identity)

  protected val realm: Realm =
    Realm(
      credentials => credentials.password == s"${credentials.user}-secret",
      Credentials(UserName("alice"), "alice-secret"),
      policy,
      Transport.Unprotected
    )

  protected def secured: PekkoPlatform = started(realm)

  protected def started(checked: Realm): PekkoPlatform =
    ContainerTools.await(
      PekkoPlatform
        .main(
          PlatformName("net"),
          Endpoint.loopback(Port.Any),
          Port.Any,
          100,
          Security.none,
          checked
        )
    )

  protected def join(
      main: PekkoPlatform,
      login: Login
  ): PekkoPlatform =
    ContainerTools.await(
      PekkoPlatform.join(
        Endpoint.loopback(ContainerTools.joinPort(main)),
        Endpoint.loopback(Port.Any),
        Port.Any,
        Security.none,
        login
      )
    )

  protected val bob: Login =
    Login(
      Credentials(UserName("bob"), "bob-secret"),
      Policy.unrestricted,
      Transport.Unprotected
    )

  protected def recorder(got: LinkedBlockingQueue[AclMessage]): PekkoAgent =
    PekkoAgent(_ => {
      Behaviors.receiveMessage[AclMessage](message => {
        got.put(message)
        Behaviors.same
      })
    })

  // 起動したら `messages` を送り、届いた返事を `got` に入れます
  protected def sender(
      messages: Seq[AclMessage],
      got: LinkedBlockingQueue[AclMessage]
  ): PekkoAgent =
    PekkoAgent(context => {
      messages.foreach(context.send)
      Behaviors.receiveMessage[AclMessage](message => {
        got.put(message)
        Behaviors.same
      })
    })

  protected def next(got: LinkedBlockingQueue[AclMessage]): AclMessage =
    Option(got.poll(30, TimeUnit.SECONDS)).getOrElse(fail("no message"))

  protected def request(main: PekkoPlatform, content: String): AclMessage =
    AclMessage(
      Performative.Request,
      Seq(main.agentId(LocalName("ams"))),
      content
    )
      .copy(
        language = "fipa-sl",
        ontology = "JADE-Agent-Management",
        protocol = "fipa-request"
      )

  // それぞれに、相手の名前を中身にして通知します
  protected def greetings(
      main: PekkoPlatform,
      names: String*
  ): Seq[AclMessage] =
    names.map(name => {
      AclMessage(
        Performative.Inform,
        Seq(main.agentId(LocalName(name))),
        name
      )
    })

  protected def kill(main: PekkoPlatform, name: String): AclMessage =
    request(
      main,
      "((action (agent-identifier :name ams@net) (kill-agent " +
        s":agent (agent-identifier :name $name@net))))"
    )
}
