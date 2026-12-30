package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.local.Topics
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.security.crypto.Keyring
import io.github.kijuky.jade.zio.jicp.ContainerAgents
import io.github.kijuky.jade.zio.jicp.ZioEngine
import zio.Promise
import zio.Queue
import zio.Scope
import zio.ZIO

import java.util.concurrent.atomic.AtomicReference

/** ほかのコンテナーから続けて届いたメッセージを、届いた順に送ります。
  *
  * プラットフォームができあがる前に届かせて、できあがるのを同時に待たせます。順番を保たなければ、ここで入れ替わります。
  */
class ContainerOrderSuite extends munit.FunSuite {
  private val sender = AgentId("sender@near")
  private val numbers = Seq.tabulate(500)(_.toString)

  private def inform(to: AgentId, number: String): AclMessage =
    AclMessage(Performative.Inform, Seq(to), number)
      .copy(sender = Some(sender), conversationId = ConversationId(number))

  // `near` ができあがる前に `arrive` を呼び、できあがってから、`recorder` に届いたものを集めます
  private def received(
      near: ZioPlatform,
      recorder: ZioPlatform,
      name: LocalName
  )(arrive: ContainerAgents => Unit): ZIO[Scope, Throwable, Seq[AclMessage]] =
    for {
      got <- Queue.unbounded[AclMessage]
      _ <- recorder.spawn(name, ZioTesting.recorder(got))
      engine <- ZioEngine.make
      residents <- Residents.make
      ready <- Promise.make[Nothing, ZioPlatform]
      agents =
        ContainerAgents(
          residents,
          Topics(),
          AtomicReference(Option.empty[Keyring]),
          ready,
          "",
          engine,
          identity
        )
      // できあがるまで待たせずに、呼び出し元に返します
      _ <- ZIO.attemptBlocking(arrive(agents))
      _ <- ready.succeed(near)
      messages <- ZIO.foreach(numbers)(_ => got.take)
    } yield messages

  test("参加したコンテナーの代わりに外へ送るとき、届いた順を保つ") {
    val got =
      ZioTesting.run(for {
        near <- ZioPlatform.local(PlatformName("near"))
        far <-
          ZioPlatform.start(PlatformName("far"), Endpoint.loopback(Port.Any))
        name = LocalName("counter")
        messages <-
          received(near, far, name)(agents => {
            numbers.foreach(number => {
              val to = far.agentId(name)
              agents.routeOut(inform(to, number), to)
            })
          })
      } yield messages.map(_.content))
    assertEquals(got, numbers)
  }

  test("届けられなかったことを、届いた順に送信者に通知する") {
    val nobody = AgentId("nobody@near")
    val got =
      ZioTesting.run(for {
        near <- ZioPlatform.local(PlatformName("near"))
        messages <-
          received(near, near, LocalName(sender.localName))(agents => {
            numbers.foreach(number => {
              agents.undeliverable(inform(nobody, number), nobody, "not here")
            })
          })
      } yield messages.map(_.conversationId.toString))
    assertEquals(got, numbers)
  }
}
