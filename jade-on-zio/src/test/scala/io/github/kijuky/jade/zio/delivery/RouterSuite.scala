package io.github.kijuky.jade.zio.delivery

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.zio.ZioTesting
import zio.Queue
import zio.Scope
import zio.UIO
import zio.ZIO

import java.io.IOException

class RouterSuite extends munit.FunSuite {
  private val sender = AgentId("sender@zio")
  private val down = TransportAddress("http://down/acc")
  private val up = TransportAddress("http://up/acc")

  // このプラットフォームに居るのは送信者だけです。`up` だけに届きます
  private def withRouter[A](send: Router => UIO[Unit])(
      check: (Queue[AclMessage], Queue[TransportAddress]) => UIO[A]
  ): A =
    ZioTesting.run(for {
      local <- Queue.unbounded[AclMessage]
      posted <- Queue.unbounded[TransportAddress]
      router <- router(local, posted)
      _ <- send(router)
      result <- check(local, posted)
    } yield result)

  private def inform(from: AgentId, to: AgentId): AclMessage =
    AclMessage(Performative.Inform, Seq(to), "x").copy(sender = Some(from))

  private def route[A](to: AgentId)(
      check: (Queue[AclMessage], Queue[TransportAddress]) => UIO[A]
  ): A =
    withRouter(_.route(inform(sender, to)))(check)

  private def router(
      local: Queue[AclMessage],
      posted: Queue[TransportAddress]
  ): ZIO[Scope, Nothing, Router] =
    ZIO
      .scope
      .flatMap(Outboxes.make)
      .map(outboxes => {
        Router(
          PlatformName("zio"),
          AgentId("ams@zio"),
          (name, message) => {
            ZIO.when(name.localName == sender.localName)(
              local.offer(message)
            ).map(
              _.isDefined
            )
          },
          None,
          _ => Nil,
          (url, _, _) => {
            posted.offer(url) *>
              ZIO.unless(url == up)(ZIO.fail(IOException("down"))).unit
          },
          outboxes
        )
      })

  private def failure(message: AclMessage) =
    (message.performative, message.sender.map(_.name))

  test("どの URL にも届かなければ、送信者に AMS の FAILURE を返す") {
    val got =
      route(AgentId("far@other", Seq(down, down)))((local, posted) => {
        local.take.zip(posted.takeAll.map(_.toList))
      })
    assertEquals(
      (failure(got.head), got.last),
      ((Performative.Failure, Option("ams@zio")), Seq(down, down))
    )
  }

  test("届かない URL の次を試し、届けば通知しない") {
    val got =
      route(AgentId("far@other", Seq(down, up)))((local, posted) => {
        posted.take.zip(posted.take).zip(local.size)
      })
    assertEquals(got, (down, up, 0))
  }

  test("このプラットフォームに居ない宛先にも、送信者に AMS の FAILURE を返す") {
    val got =
      route(AgentId("nobody@zio", Seq(up)))((local, posted) => {
        local.take.zip(posted.size)
      })
    assertEquals(
      (failure(got.head), got.last),
      ((Performative.Failure, Option("ams@zio")), 0)
    )
  }

  private def received(from: AgentId, to: AgentId): (Int, Int) =
    withRouter(_.receive(inform(from, to), Seq(to)))((local, posted) => {
      local.size.zip(posted.size)
    })

  test("外から届いた、このプラットフォームを名乗る送信者のものは配らない") {
    assertEquals(received(AgentId("ams@zio"), sender), (0, 0))
    assertEquals(received(AgentId("far@other"), sender), (1, 0))
  }

  test("外から届いた、別のプラットフォーム宛てのものは転送しない") {
    val elsewhere = AgentId("far@elsewhere", Seq(up))
    assertEquals(received(AgentId("far@other"), elsewhere), (0, 0))
  }

  test("送り終えた宛先は、残さない") {
    val left =
      ZioTesting.run(for {
        outboxes <- ZIO.scope.flatMap(Outboxes.make)
        done <- Queue.unbounded[Int]
        _ <-
          ZIO.foreachDiscard(1 to 100)(number => {
            outboxes.execute(s"peer$number", _ => ZIO.unit)(
              done.offer(number).unit
            )
          })
        _ <- ZIO.foreachDiscard(1 to 100)(_ => done.take)
        // クリーンアップは、task の後に動きます
        remaining <- outboxes.destinations.repeatUntil(_ == 0)
      } yield remaining)
    assertEquals(left, 0)
  }
}
