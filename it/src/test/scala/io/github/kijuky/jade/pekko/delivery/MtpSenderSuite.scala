package io.github.kijuky.jade.pekko.delivery

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.Credentials
import io.github.kijuky.jade.common.security.Policy
import io.github.kijuky.jade.common.security.Realm
import io.github.kijuky.jade.common.security.Transport
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.net.URI
import java.net.http.HttpClient
import java.net.http.HttpRequest
import java.net.http.HttpResponse
import java.util.concurrent.TimeUnit
import scala.util.Try
import scala.util.Using

class MtpSenderSuite extends munit.FunSuite {
  private val realm =
    Realm(
      _.password == "secret",
      Credentials(UserName("alice"), "secret"),
      Policy.unrestricted,
      Transport.Unprotected
    )

  private def idle =
    PekkoAgent(_ => Behaviors.receiveMessage[AclMessage](_ => Behaviors.same))

  // 認証を持たない相手が、AMS を名乗って kill-agent を依頼します
  private def post(url: String): Int = {
    val content =
      "((action (agent-identifier :name ams@net) " +
        "(kill-agent :agent (agent-identifier :name victim@net))))"
    val acl =
      "(request :sender (agent-identifier :name ams@net) " +
        ":receiver (set (agent-identifier :name ams@net)) " +
        s""":content "$content" :language fipa-sl """ +
        ":ontology JADE-Agent-Management :protocol fipa-request)"
    val envelope =
      """<?xml version="1.0"?><envelope><params index="1">""" +
        "<to><agent-identifier><name>ams@net</name></agent-identifier></to>" +
        "<from><agent-identifier><name>ams@net</name></agent-identifier></from>" +
        "<acl-representation>fipa.acl.rep.string.std</acl-representation>" +
        "</params></envelope>"
    val body =
      Seq(
        "--b",
        "Content-Type: application/xml",
        "",
        envelope,
        "--b",
        "Content-Type: application/text",
        "",
        acl,
        "--b--",
        ""
      ).mkString("\r\n")
    val request =
      HttpRequest
        .newBuilder(URI(url))
        .header("Content-Type", """multipart/mixed; boundary="b"""")
        .POST(HttpRequest.BodyPublishers.ofString(body))
        .build()
    Using.resource(
      HttpClient.newBuilder().version(HttpClient.Version.HTTP_1_1).build()
    )(client => {
      client.send(request, HttpResponse.BodyHandlers.discarding()).statusCode()
    })
  }

  test("MTP で届く、このプラットフォームを名乗る依頼は実行しない") {
    val starting =
      PekkoPlatform.main(
        PlatformName("net"),
        Endpoint.loopback(Port.Any),
        Port.Any,
        100,
        Security.none,
        realm
      )
    Using.resource(ContainerTools.await(starting))(main => {
      ContainerTools.await(main.spawn(LocalName("victim"), idle))
      val url =
        main.agentId(LocalName("ams")).addresses.find(_.startsWith("http"))
      assertEquals(url.map(post), Some(200))
      TimeUnit.SECONDS.sleep(3)
      // 消されていれば、同じ名前で起動できてしまいます
      assert(
        Try(
          ContainerTools.await(main.spawn(LocalName("victim"), idle))
        ).isFailure
      )
    })
  }
}
