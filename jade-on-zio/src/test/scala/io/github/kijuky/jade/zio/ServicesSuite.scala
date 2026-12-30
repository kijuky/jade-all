package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.df.AgentDescription
import io.github.kijuky.jade.common.df.DfCodec
import io.github.kijuky.jade.common.df.Operation
import io.github.kijuky.jade.common.df.Service
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import zio.Duration
import zio.Promise
import zio.Task
import zio.ZIO

/** プラットフォームが起動する AMS と DF に、エージェントから頼みます。 */
class ServicesSuite extends munit.FunSuite {
  private val within = Duration.fromSeconds(10)

  // `requests` を順に送り、それぞれの返事を集めます
  private def ask(
      platform: ZioPlatform,
      requests: Seq[AclMessage]
  ): Task[Seq[AclMessage]] =
    ask(platform, "asker", requests)

  private def ask(
      platform: ZioPlatform,
      asker: String,
      requests: Seq[AclMessage]
  ): Task[Seq[AclMessage]] =
    for {
      got <- Promise.make[Nothing, Seq[AclMessage]]
      _ <-
        platform.spawn(
          LocalName(asker),
          ZioAgent(context => {
            ZIO
              .foreach(requests)(context.ask(_, within).someOrFailException)
              .flatMap(got.succeed)
          })
        )
      replies <- got.await
    } yield replies

  private def management(platform: ZioPlatform, action: String) = {
    val ams = platform.agentId(LocalName("ams"))
    val content = s"((action (agent-identifier :name ${ams.name}) ($action)))"
    AclMessage(Performative.Request, Seq(ams), content).copy(
      language = "fipa-sl",
      ontology = "JADE-Agent-Management"
    )
  }

  test("DF に登録して、サービスで探す") {
    val found =
      ZioTesting.run(for {
        platform <- ZioPlatform.local(PlatformName("zio"))
        df = platform.agentId(LocalName("df"))
        echo = platform.agentId(LocalName("echo"))
        described = AgentDescription(Some(echo), Seq(Service("echo")))
        replies <-
          ask(
            platform,
            Seq(
              DfCodec.message(df, Operation.Register, described),
              DfCodec.message(
                df,
                Operation.Search,
                AgentDescription(None, Seq(Service("echo")))
              )
            )
          )
      } yield replies.map(reply => {
        (reply.performative, DfCodec.readResult(reply.content).toOption)
      }))
    assertEquals(
      found.map(_.head),
      Seq(Performative.Inform, Performative.Inform)
    )
    assertEquals(
      found.last.last.map(_.flatMap(_.agent).map(_.name)),
      Some(Seq("echo@zio"))
    )
  }

  test("AMS が、クラス名でエージェントを作り、場所を答え、止める") {
    val replies =
      ZioTesting.run(
        for {
          platform <- ZioPlatform.local(PlatformName("zio"))
          className = classOf[EchoProvider].getName
          created <-
            ask(
              platform,
              Seq(
                management(
                  platform,
                  s"""create-agent :agent-name made :class-name "$className" :arguments (sequence hi)"""
                ),
                management(
                  platform,
                  "where-is-agent :agent-identifier (agent-identifier :name made@zio)"
                )
              )
            )
          echoed <- askEcho(platform, platform.agentId(LocalName("made")))
          killed <-
            ask(
              platform,
              "killer",
              Seq(
                management(
                  platform,
                  "kill-agent :agent (agent-identifier :name made@zio)"
                )
              )
            )
          names <- platform.agentNames.repeatUntil(!_.contains("made"))
        } yield (
          (created ++ killed).map(_.performative),
          created.last.content.contains("Main-Container"),
          echoed,
          names.filter(Set("ams", "df", "made").contains).sorted
        )
      )
    assertEquals(
      replies,
      (
        Seq(Performative.Inform, Performative.Inform, Performative.Inform),
        true,
        Some("hi:x"),
        Seq("ams", "df")
      )
    )
  }

  private def askEcho(platform: ZioPlatform, to: AgentId) =
    for {
      got <- Promise.make[Nothing, Option[String]]
      _ <-
        platform.spawn(
          LocalName("echoer"),
          ZioAgent(context => {
            context
              .ask(AclMessage(Performative.Request, Seq(to), "x"), within)
              .flatMap(reply => got.succeed(reply.map(_.content)))
          })
        )
      reply <- got.await
    } yield reply
}
