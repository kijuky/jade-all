package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.Topic
import zio.Promise
import zio.Queue
import zio.ZIO

/** トピックの登録と、トピック宛ての送信を、1 つのコンテナーで確かめます。 */
class TopicSuite extends munit.FunSuite {
  private val name = PlatformName("zio")

  private def inform(to: AgentId, content: String): AclMessage =
    AclMessage(Performative.Inform, Seq(to), content)

  test("登録したエージェントだけに届き、登録を外すと届かない") {
    val heard =
      ZioTesting.run(for {
        platform <- ZioPlatform.local(name)
        got <- Queue.unbounded[String]
        all = ZioTesting.subscriber(Topic("news.*"), got)
        one <- platform.spawn(LocalName("one"), all)
        _ <- got.take
        _ <- platform.spawn(LocalName("two"), all)
        _ <- got.take
        _ <- platform.send(inform(Topic("news.today"), "a"))
        both <- got.take.zip(got.take)
        _ <- platform.send(inform(Topic("sports"), "b"))
        _ <- platform.send(inform(one, "leave"))
        left <- got.take
        _ <- platform.send(inform(Topic("news"), "c"))
        rest <- got.take
        // 外した後に届いていれば、これより先に入っています
        _ <- platform.send(inform(one, "direct"))
        direct <- got.take
      } yield (Set(both.head, both.last), Seq(left, rest, direct)))
    assertEquals(
      heard,
      (Set("one:a", "two:a"), Seq("one:left", "two:c", "one:direct"))
    )
  }

  test("エージェントが終わると登録が外れ、同じ名前で起動し直しても届かない") {
    val first =
      ZioTesting.run(for {
        platform <- ZioPlatform.local(name)
        got <- Queue.unbounded[String]
        again <- Queue.unbounded[AclMessage]
        news = Topic("news")
        one = LocalName("one")
        id <- platform.spawn(one, ZioTesting.subscriber(news, got))
        _ <- got.take
        _ <- platform.kill(one)
        _ <- platform.agentNames.repeatUntil(!_.contains("one"))
        _ <- platform.spawn(one, ZioTesting.recorder(again))
        _ <- platform.send(inform(news, "lost"))
        _ <- platform.send(inform(id, "direct"))
        message <- again.take
      } yield message.content)
    assertEquals(first, "direct")
  }

  // 1 つのエージェントに `act` をさせ、渡された文字列を返します
  private def reported(
      act: (AgentContext, Promise[Nothing, String]) => ZIO[
        Any,
        Throwable,
        Any
      ]
  ): String =
    ZioTesting.run(for {
      platform <- ZioPlatform.local(name)
      got <- Promise.make[Nothing, String]
      _ <- platform.spawn(LocalName("one"), ZioAgent(act(_, got)))
      told <- got.await
    } yield told)

  test("登録したエージェントが居なくても、送信者に FAILURE を返さない") {
    val first =
      reported((context, got) => {
        context.send(inform(Topic("news"), "x")) *>
          context.send(inform(context.id, "own")) *>
          context.receive.flatMap(message => got.succeed(message.content))
      })
    assertEquals(first, "own")
  }

  test("トピックでないものには登録できない") {
    val problem =
      reported((context, got) => {
        context
          .register(AgentId("two@zio"))
          .foldZIO(
            error => got.succeed(error.getMessage),
            _ => got.succeed("registered")
          )
      })
    assertEquals(problem, "two@zio is not a topic")
  }
}
