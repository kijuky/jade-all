package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.util.Using

class PekkoPlatformSuite extends munit.FunSuite {

  test("同じ名前のエージェントは起動できない") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.start(PlatformName("solo"), port = Port.Any)
      )
    )(platform => {
      ContainerTools.await(
        platform.spawn(LocalName("echo"), ContainerTools.echo)
      )

      intercept[IllegalArgumentException] {
        ContainerTools.await(
          platform.spawn(LocalName("echo"), ContainerTools.echo)
        )
      }
    })
  }

  test("メインコンテナーに届かなければ、参加は失敗する") {
    val joining = PekkoPlatform.join(Endpoint.loopback(ContainerTools.freePort))

    intercept[Exception](ContainerTools.await(joining))
  }

  test("起動の処理の中で送ったメッセージが届く") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.start(PlatformName("early"), port = Port.Any)
      )
    )(platform => {
      val received = LinkedBlockingQueue[String]()
      ContainerTools.await(
        platform.spawn(
          LocalName("self"),
          PekkoAgent(context => {
            context.send(
              AclMessage(
                Performative.Inform,
                receivers = Seq(context.id),
                content = "hello"
              )
            )
            Behaviors.receiveMessage[AclMessage](message => {
              received.put(message.content)
              Behaviors.same
            })
          })
        )
      )

      assertEquals(received.poll(10, TimeUnit.SECONDS), "hello")
    })
  }
}
