package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.Topic
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.typed.scaladsl.Behaviors
import zio.Duration
import zio.Queue
import zio.Scope
import zio.ZIO

import scala.concurrent.ExecutionContext.Implicits.*

/** ZIO のコンテナーと、オリジナルの JADE や ZIO のコンテナーとの間で、トピックの登録と配信が伝わることを確かめます。 */
class ZioTopicSuite extends ZioTopicTools {
  private val listener = AgentId("listener@net")

  // judge と、`news` に登録した early の居るメインコンテナーです
  private def started(
      got: Queue[String],
      port: Port
  ): ZIO[Scope, Throwable, ZioPlatform] =
    for {
      main <-
        ZioPlatform.main(PlatformName("net"), Endpoint.loopback(port), any)
      _ <- main.spawn(LocalName("judge"), judge(got))
      news = ZioTesting.subscriber(Topic("news"), got)
      _ <- main.spawn(LocalName("early"), news)
      _ <- got.take
    } yield main

  test("ZIO がメインのとき、トピックに送ると、どのコンテナーのエージェントにも届く") {
    val heard =
      ZioTesting.run(Duration.fromSeconds(80))(for {
        got <- Queue.unbounded[String]
        port = ContainerTools.freePort
        main <- started(got, port)
        _ <- jade.listener(port)
        _ <- got.take
        // 後から参加した JADE のコンテナーにも、先の登録が伝わっています
        one <- spread(got, 2)(main, listener, "publish news one")
        far <- ZioPlatform.join(Endpoint.loopback(port))
        today = ZioTesting.subscriber(Topic("news.today"), got)
        _ <- far.spawn(LocalName("late"), today)
        _ <- got.take
        two <- spread(got, 2)(main, Topic("news.today"), "two")
        three <- spread(got, 2)(far, Topic("news"), "three")
        four <- spread(got, 2)(main, listener, "publish news.today four")
        _ <- spread(got, 1)(main, AgentId("early@net"), "leave")
        five <- spread(got, 1)(far, Topic("news"), "five")
      } yield Seq(one, two, three, four, five))
    assertEquals(
      heard,
      Seq(
        "early:one listener:one",
        "late:two listener:two",
        "early:three listener:three",
        "late:four listener:four",
        "listener:five"
      )
    )
  }

  test("JADE がメインのとき、参加した ZIO のエージェントもトピックで受け取る") {
    val heard =
      ZioTesting.run(Duration.fromSeconds(80))(for {
        got <- Queue.unbounded[String]
        port = ContainerTools.freePort
        _ <- jade.topics(port)
        member <- ZioPlatform.join(Endpoint.loopback(port))
        _ <- member.spawn(LocalName("judge"), judge(got))
        today = ZioTesting.subscriber(Topic("news.today"), got)
        _ <- member.spawn(LocalName("late"), today)
        _ <- got.take
        _ <- jade.listener(port)
        _ <- got.take
        one <- spread(got, 2)(member, listener, "publish news.today one")
        two <- spread(got, 2)(member, Topic("news.today"), "two")
      } yield Seq(one, two))
    assertEquals(heard, Seq("late:one listener:one", "late:two listener:two"))
  }

  test("Pekko のコンテナーとも、トピックを送り合う") {
    val heard =
      ZioTesting.run(Duration.fromSeconds(60))(for {
        got <- Queue.unbounded[String]
        port = ContainerTools.freePort
        main <- started(got, port)
        pekko <-
          ZIO.acquireRelease(
            ZIO.fromFuture(_ => PekkoPlatform.join(Endpoint.loopback(port)))
          )(found => ZIO.attemptBlocking(found.close()).ignore)
        // 自分が登録したトピックに送ってから、受け取ったものを judge に通知します
        agent =
          PekkoAgent(context => {
            context
              .register(Topic("news"))
              .foreach(_ => {
                context.send(
                  AclMessage(Performative.Inform, Seq(Topic("news")), "one")
                )
              })
            Behaviors.receiveMessage[AclMessage](message => {
              val heard = s"pekko:${message.content}"
              context.send(
                AclMessage(
                  Performative.Inform,
                  Seq(AgentId("judge@net")),
                  heard
                )
              )
              Behaviors.same
            })
          })
        _ <- ZIO.fromFuture(_ => pekko.spawn(LocalName("pekko"), agent))
        one <- got.take.zip(got.take)
        two <- spread(got, 2)(main, Topic("news"), "two")
      } yield (Set(one.head, one.last), two))
    assertEquals(heard, (Set("early:one", "pekko:one"), "early:two pekko:two"))
  }
}
