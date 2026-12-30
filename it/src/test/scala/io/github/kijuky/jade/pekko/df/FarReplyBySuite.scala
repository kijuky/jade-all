package io.github.kijuky.jade.pekko.df

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.time.Instant
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.util.Using

/** 子の DF に尋ねる検索の返事の期限が遠くても、DF は動き続けます。 */
class FarReplyBySuite extends munit.FunSuite {
  private val df = AgentId("df@far")

  private def request(content: String, conversation: String): AclMessage =
    AclMessage(Performative.Request, Seq(df), content).copy(
      language = "fipa-sl",
      ontology = "FIPA-Agent-Management",
      protocol = "fipa-request",
      conversationId = ConversationId(conversation)
    )

  private val register =
    "((action (agent-identifier :name df@far) (register (df-agent-description" +
      " :name (agent-identifier :name child@elsewhere" +
      " :addresses (sequence http://127.0.0.1:1/acc))" +
      " :services (set (service-description :name c :type fipa-df))))))"

  private def search(constraints: String): String =
    "((action (agent-identifier :name df@far) (search (df-agent-description" +
      " :services (set (service-description :type nothing)))" +
      s" (search-constraints $constraints))))"

  test("遠い未来の reply-by で子の DF を検索しても、次の依頼に答える") {
    val got = answers(Instant.parse("9999-01-01T00:00:00Z"))

    assert(got.contains(s"after:${Performative.Inform}"), got)
  }

  test("遠い過去の reply-by の検索にも返事をする") {
    val got = answers(Instant.parse("0001-01-01T00:00:00Z"))

    assert(got.exists(_.startsWith("far:")), got)
  }

  // 子の DF を登録してから、reply-by を付けた検索と、次の検索を送ります
  private def answers(replyBy: Instant): Seq[String] =
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.start(PlatformName("far"), port = Port.Any)
      )
    )(platform => {
      val answered = LinkedBlockingQueue[String]()
      val far =
        request(search(":max-depth 1 :max-results 1"), "far")
          .copy(replyBy = Some(replyBy))
      val client =
        PekkoAgent(context => {
          context.send(request(register, "register"))
          Behaviors.receiveMessage[AclMessage](message => {
            if (message.conversationId == "register") {
              context.send(far)
              context.send(request(search(""), "after"))
            }
            answered.put(s"${message.conversationId}:${message.performative}")
            Behaviors.same
          })
        })
      ContainerTools.await(platform.spawn(LocalName("client"), client))

      Seq.fill(3)(String.valueOf(answered.poll(20, TimeUnit.SECONDS)))
    })
}
