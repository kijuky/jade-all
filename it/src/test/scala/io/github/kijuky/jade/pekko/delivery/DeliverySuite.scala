package io.github.kijuky.jade.pekko.delivery

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.ReplyId
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.util.Using

class DeliverySuite extends munit.FunSuite {

  private def started(name: String): PekkoPlatform =
    ContainerTools.await(
      PekkoPlatform.start(PlatformName(name), port = Port.Any)
    )

  // `request` を送り、最初に返ってきたメッセージを返します
  private def answerTo(
      platform: PekkoPlatform,
      request: AclMessage
  ): AclMessage =
    answerTo(platform, request, "asker")

  private def answerTo(
      platform: PekkoPlatform,
      request: AclMessage,
      asker: String
  ): AclMessage = {
    val replies = LinkedBlockingQueue[AclMessage]()
    ContainerTools.await(
      platform.spawn(
        LocalName(asker),
        PekkoAgent(context => {
          context.send(request)
          Behaviors.receiveMessage[AclMessage](message => {
            replies.put(message)
            Behaviors.same
          })
        })
      )
    )
    replies.poll(10, TimeUnit.SECONDS)
  }

  private def request(to: AgentId): AclMessage =
    AclMessage(Performative.Request, Seq(to), "hello").copy(
      conversationId = ConversationId("c1"),
      replyWith = ReplyId("r1")
    )

  test("名前の大文字と小文字を区別しないで届ける") {
    Using.resource(started("Case"))(platform => {
      ContainerTools.await(
        platform.spawn(LocalName("echo"), ContainerTools.echo)
      )

      val reply = answerTo(platform, request(AgentId("ECHO@case")))

      assertEquals(reply.content, "pekko:hello")
    })
  }

  test("届けられなければ、ams から failure が返る") {
    Using.resource(started("lost"))(platform => {
      val reply =
        answerTo(platform, request(platform.agentId(LocalName("nobody"))))

      assertEquals(reply.performative, Performative.Failure)
      assertEquals(reply.sender.map(_.localName), Some(LocalName("ams")))
      assertEquals(reply.conversationId, "c1")
      assertEquals(reply.inReplyTo, "r1")
      assert(reply.content.contains("internal-error"), reply.content)
    })
  }

  test("宛先のアドレスに送れなければ、次のアドレスを試す") {
    Using.resources(started("left"), started("right"))((left, right) => {
      ContainerTools.await(right.spawn(LocalName("echo"), ContainerTools.echo))
      val dead = s"http://127.0.0.1:${ContainerTools.freePort}/acc"
      val to = AgentId("echo@right", Seq(TransportAddress(dead), right.address))

      val reply = answerTo(left, request(to))

      assertEquals(reply.content, "pekko:hello")
    })
  }

  /** こちらのメインコンテナーと、参加したコンテナーを作ります。 */
  private def withMember(name: String)(
      body: (PekkoPlatform, PekkoPlatform) => Unit
  ): Unit = {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName(name), port = Port.Any)
      )
    )(main => {
      val mainPort = ContainerTools.joinPort(main)
      Using.resource(
        ContainerTools.await(PekkoPlatform.join(Endpoint.loopback(mainPort)))
      )(
        body(main, _)
      )
    })
  }

  test("参加したコンテナーと、別のプラットフォームが、両方向で送れる") {
    Using.resource(started("far"))(far => {
      withMember("home")((_, member) => {
        ContainerTools.await(far.spawn(LocalName("echo"), ContainerTools.echo))
        ContainerTools.await(
          member.spawn(LocalName("member-echo"), ContainerTools.echo)
        )

        val out = answerTo(member, request(far.agentId(LocalName("echo"))))
        val in =
          answerTo(far, request(member.agentId(LocalName("member-echo"))))

        assertEquals(out.content, "pekko:hello")
        assertEquals(in.content, "pekko:hello")
      })
    })
  }

  test("こちらのメインコンテナーに参加して、コンテナーをまたいで両方向で送れる") {
    withMember("both")((main, member) => {
      ContainerTools.await(
        main.spawn(LocalName("main-echo"), ContainerTools.echo)
      )
      ContainerTools.await(
        member.spawn(LocalName("member-echo"), ContainerTools.echo)
      )

      val down = answerTo(main, request(main.agentId(LocalName("member-echo"))))
      val up =
        answerTo(
          member,
          request(member.agentId(LocalName("main-echo"))),
          "asker2"
        )

      assertEquals(down.content, "pekko:hello")
      assertEquals(up.content, "pekko:hello")
    })
  }

  test("別のコンテナーにある名前では、エージェントを起動できない") {
    withMember("names")((main, member) => {
      ContainerTools.await(
        main.spawn(LocalName("main-echo"), ContainerTools.echo)
      )
      ContainerTools.await(
        member.spawn(LocalName("member-echo"), ContainerTools.echo)
      )

      intercept[RuntimeException](
        ContainerTools.await(
          member.spawn(LocalName("Main-Echo"), ContainerTools.echo)
        )
      )
      intercept[IllegalArgumentException](
        ContainerTools.await(
          main.spawn(LocalName("Member-Echo"), ContainerTools.echo)
        )
      )

      val reply =
        answerTo(main, request(main.agentId(LocalName("member-echo"))))
      assertEquals(reply.content, "pekko:hello")
    })
  }
}
