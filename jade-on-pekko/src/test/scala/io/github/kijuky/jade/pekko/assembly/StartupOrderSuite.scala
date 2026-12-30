package io.github.kijuky.jade.pekko.assembly

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.concurrent.Await
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.Promise
import scala.concurrent.duration.*
import scala.util.Using

/** プラットフォームができあがる前に届いたものも、できあがってから、届いた順に扱います。 */
class StartupOrderSuite extends munit.FunSuite {
  private val any = Endpoint.loopback(Port.Any)
  private val numbers = Seq.tabulate(100)(_.toString)
  private val name = LocalName("recorder")

  private def await[A](future: Future[A]): A =
    Await.result(future, 30.seconds)

  private def recorder(got: LinkedBlockingQueue[AclMessage]): PekkoAgent =
    PekkoAgent(_ => {
      Behaviors.receiveMessage[AclMessage](message => {
        got.put(message)
        Behaviors.same
      })
    })

  private def next(got: LinkedBlockingQueue[AclMessage]): AclMessage =
    Option(got.poll(10, TimeUnit.SECONDS)).getOrElse(fail("no message"))

  // ほかのコンテナーと通信し始めて、できあがる前に、`arrive` を呼びます
  private def started(arrive: LocalAgents => Unit): PekkoPlatform = {
    val connecting = Promise[LocalAgents]()
    val connected = Promise[Unit]()
    val created =
      PlatformWiring.create(
        Scopes.owned,
        (local, _) => {
          connecting.success(local)
          connected.future.map(_ => ("near", None))(using
            ExecutionContext.global
          )
        },
        any,
        Security.none,
        identity,
        None
      )
    arrive(await(connecting.future))
    connected.success(())
    await(created)
  }

  // 別のプラットフォームのエージェントに届いたものを、`numbers` の数だけ集めます
  private def received(
      arrive: (LocalAgents, AgentId, String) => Unit
  ): Seq[AclMessage] =
    Using.resource(
      await(PekkoPlatform.start(PlatformName("far"), port = Port.Any))
    )(far => {
      val got = LinkedBlockingQueue[AclMessage]()
      val to = await(far.spawn(name, recorder(got)))
      val near =
        started(local => {
          numbers.foreach(arrive(local, to, _))
        })
      Using.resource(near)(_ => numbers.map(_ => next(got)))
    })

  test("ほかのコンテナーの代わりに外へ送るとき、届いた順を保つ") {
    val got =
      received((local, to, number) => {
        local.routeOut(AclMessage(Performative.Inform, Seq(to), number), to)
      })
    assertEquals(got.map(_.content), numbers)
  }

  test("届けられなかったことを、届いた順に送信者に通知する") {
    val nobody = AgentId("nobody@near")
    val got =
      received((local, sender, number) => {
        val message =
          AclMessage(Performative.Inform, Seq(nobody), number).copy(
            sender = Some(sender),
            conversationId = ConversationId(number)
          )
        local.undeliverable(message, nobody, "not here")
      })
    assertEquals(got.map(_.conversationId.toString), numbers)
  }

  test("監視ツールに、起きた順に通知する") {
    val near =
      started(local => {
        local.publish(
          PlatformEvent.AgentBorn(LocalName("gone"), ContainerName.Main)
        )
        local.publish(PlatformEvent.AgentDead(LocalName("gone")))
      })
    val told =
      Using.resource(near)(platform => {
        val got = LinkedBlockingQueue[AclMessage]()
        val tool = await(platform.spawn(name, recorder(got)))
        platform.introspection.subscribe(
          tool,
          AclMessage(Performative.Inform, Seq(tool), ""),
          Expression.list("ap-description", Nil)
        )
        platform.introspection.publish(
          PlatformEvent.AgentBorn(LocalName("last"), ContainerName.Main)
        )
        // 最後の通知まで集めます
        Iterator
          .continually(next(got).content)
          .takeWhile(!_.contains("last@near"))
          .toSeq
      })
    assert(told.nonEmpty)
    assertEquals(told.filter(_.contains("gone@near")), Seq.empty)
  }
}
