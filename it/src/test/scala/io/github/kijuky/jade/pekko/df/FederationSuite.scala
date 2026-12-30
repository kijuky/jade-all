package io.github.kijuky.jade.pekko.df

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.df.AgentDescription
import io.github.kijuky.jade.common.df.DfCodec
import io.github.kijuky.jade.common.df.Operation
import io.github.kijuky.jade.common.df.Service
import io.github.kijuky.jade.common.df.federation.Iterations
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import org.apache.pekko.actor.typed.Behavior
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import scala.concurrent.Await
import scala.concurrent.Future
import scala.concurrent.Promise
import scala.concurrent.duration.*
import scala.util.Using

/** DF どうしの連合と、少しずつ返す検索を確かめます。 */
class FederationSuite extends munit.FunSuite {

  private def await[A](future: Future[A]): A =
    Await.result(future, 30.seconds)

  // 1 つ送って、返事を 1 つ受け取ります
  private def ask(
      platform: PekkoPlatform,
      asker: String,
      message: AclMessage
  ): AclMessage = {
    val got = Promise[AclMessage]()
    val definition =
      PekkoAgent(context => {
        context.send(message)
        Behaviors.receiveMessage[AclMessage](reply => {
          got.success(reply)
          Behaviors.stopped
        })
      })
    await(platform.spawn(LocalName(asker), definition))
    await(got.future)
  }

  private def echo(name: String): AgentDescription =
    AgentDescription(Some(AgentId(name)), Seq(Service("echo")))

  private def register(
      platform: PekkoPlatform,
      asker: String,
      description: AgentDescription
  ): Performative =
    ask(
      platform,
      asker,
      DfCodec.message(
        platform.agentId(LocalName("df")),
        Operation.Register,
        description
      )
    ).performative

  private def found(reply: AclMessage): Seq[String] =
    DfCodec
      .readResult(reply.content)
      .toOption
      .toSeq
      .flatten
      .flatMap(_.agent)
      .map(_.localName)
      .sorted

  private def search(
      df: AgentId,
      depth: Int,
      searchId: String
  ): AclMessage = {
    val wanted = AgentDescription(None, Seq(Service("echo")))
    AclMessage(
      Performative.Request,
      Seq(df),
      DfCodec.delegation(df, wanted, 10, depth, ConversationId(searchId))
    ).copy(conversationId = ConversationId(searchId), protocol = "fipa-request")
  }

  test("子の DF の登録も返し、同じ search-id は 2 回引き受けない") {
    Using.resource(
      await(PekkoPlatform.start(PlatformName("parent"), port = Port.Any))
    )(parent => {
      Using.resource(
        await(PekkoPlatform.start(PlatformName("child"), port = Port.Any))
      )(child => {
        val childDf = child.agentId(LocalName("df"))
        register(parent, "a", echo("local@parent"))
        register(child, "b", echo("far@child"))
        val federation =
          AgentDescription(Some(childDf), Seq(Service("fipa-df")))
        // 親と子がたがいに登録して、循環を作ります
        register(parent, "c", federation)
        val back = parent.agentId(LocalName("df"))
        register(
          child,
          "d",
          AgentDescription(Some(back), Seq(Service("fipa-df")))
        )

        val df = parent.agentId(LocalName("df"))
        assertEquals(
          found(ask(parent, "shallow", search(df, 0, "one"))),
          Seq("local")
        )
        assertEquals(
          found(ask(parent, "deep", search(df, 3, "two"))),
          Seq("far", "local")
        )
        assertEquals(
          ask(parent, "again", search(df, 3, "two")).performative,
          Performative.Failure
        )
      })
    })
  }

  test("iterated-fipa-request では、依頼のたびに次の分を返す") {
    Using.resource(
      await(PekkoPlatform.start(PlatformName("iterated"), port = Port.Any))
    )(platform => {
      Seq("x", "y", "z").foreach(name => {
        register(platform, s"register-$name", echo(s"$name@iterated"))
      })
      val got = Promise[Seq[String]]()
      val wanted = AgentDescription(None, Seq(Service("echo")))
      val df = platform.agentId(LocalName("df"))
      val request =
        AclMessage(
          Performative.Request,
          Seq(df),
          DfCodec.delegation(df, wanted, 2, 0, ConversationId("iterated"))
        ).copy(
          conversationId = ConversationId("batches"),
          protocol = Iterations.Protocol
        )
      val definition =
        PekkoAgent(context => {
          context.send(request)
          def more(seen: Seq[String]): Behavior[AclMessage] =
            Behaviors.receiveMessage[AclMessage](reply => {
              val closed = reply.userParameters.nonEmpty
              val next = seen :+ s"${found(reply).size},$closed"
              if (closed) {
                got.success(next)
                Behaviors.stopped
              } else {
                context.send(request)
                more(next)
              }
            })
          more(Nil)
        })
      await(platform.spawn(LocalName("batching"), definition))
      assertEquals(await(got.future), Seq("2,false", "1,true"))
    })
  }
}
