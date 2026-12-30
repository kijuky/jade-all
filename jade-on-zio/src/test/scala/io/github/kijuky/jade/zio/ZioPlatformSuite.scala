package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import zio.Duration
import zio.Promise
import zio.Ref
import zio.Schedule
import zio.ZIO

class ZioPlatformSuite extends munit.FunSuite {
  private val name = PlatformName("zio")
  private val second = Duration.fromSeconds(1)

  private def asker(to: AgentId, got: Promise[Nothing, Option[String]]) =
    ZioAgent(context => {
      context
        .ask(AclMessage(Performative.Request, Seq(to), "hello"), second)
        .flatMap(reply => got.succeed(reply.map(_.content)))
    })

  test("同じプラットフォームのエージェントに尋ねて答える") {
    val answer =
      ZioTesting.run(for {
        platform <- ZioPlatform.local(name)
        echo <- platform.spawn(LocalName("echo"), ZioTesting.echo("zio"))
        got <- Promise.make[Nothing, Option[String]]
        _ <- platform.spawn(LocalName("asker"), asker(echo, got))
        answer <- got.await
      } yield answer)
    assertEquals(answer, Some("zio:hello"))
  }

  test("居ない宛先には、AMS が FAILURE を返す") {
    val failure =
      ZioTesting.run(for {
        platform <- ZioPlatform.local(name)
        got <- Promise.make[Nothing, AclMessage]
        _ <-
          platform.spawn(
            LocalName("sender"),
            ZioAgent(context => {
              context.send(
                AclMessage(Performative.Inform, Seq(AgentId("nobody@zio")), "x")
              ) *> context.receive.flatMap(got.succeed)
            })
          )
        failure <- got.await
      } yield failure)
    assertEquals(failure.performative, Performative.Failure)
    assertEquals(failure.sender.map(_.name), Some("ams@zio"))
    assert(failure.content.contains("nobody@zio"), failure.content)
  }

  test("同じ名前では起動できず、止めると名前が空く") {
    val names =
      ZioTesting.run(for {
        platform <- ZioPlatform.local(name)
        _ <- platform.spawn(LocalName("echo"), ZioTesting.echo("a"))
        taken <- platform.spawn(LocalName("ECHO"), ZioTesting.echo("b")).either
        killed <- platform.kill(LocalName("echo"))
        _ <- platform.agentNames.repeatUntil(!_.contains("echo"))
        again <- platform.spawn(LocalName("echo"), ZioTesting.echo("c"))
      } yield (taken.isLeft, killed, again.name))
    assertEquals(names, (true, true, "echo@zio"))
  }

  test("失敗したエージェントは、メールボックスを引き継いでやり直す") {
    val attempts =
      ZioTesting.run(for {
        platform <- ZioPlatform.local(name)
        count <- Ref.make(0)
        done <- Promise.make[Nothing, Int]
        flaky =
          ZioAgent(context => {
            context.receive *> count
              .updateAndGet(_ + 1)
              .flatMap(n => {
                if (n < 3) ZIO.fail(IllegalStateException(s"attempt $n"))
                else done.succeed(n)
              })
          }).restarting(Schedule.recurs(5))
        id <- platform.spawn(LocalName("flaky"), flaky)
        message = AclMessage(Performative.Inform, Seq(id), "")
        _ <- ZIO.foreachDiscard(1 to 3)(_ => platform.send(message))
        attempts <- done.await
      } yield attempts)
    assertEquals(attempts, 3)
  }

  test("ticker は決まった間隔で動き、waker は 1 回だけ動く") {
    val counts =
      ZioTesting.run(for {
        ticks <- Ref.make(0)
        wakes <- Ref.make(0)
        fiber <-
          (
            Behaviour.ticker(Duration.fromMillis(10))(ticks.update(_ + 1)) <&>
              Behaviour.waker(Duration.fromMillis(10))(wakes.update(_ + 1))
          ).fork
        _ <- ticks.modify(n => (n, n)).repeatUntil(_ >= 3)
        _ <- fiber.interrupt
        woken <- wakes.modify(n => (n, n))
      } yield woken)
    assertEquals(counts, 1)
  }
}
