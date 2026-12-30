package io.github.kijuky.jade.pekko.security

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import scala.annotation.tailrec
import scala.concurrent.Promise

/** TLS のテストで使う手続きです。 */
object TlsTools {

  // JADE が受け付けを始めるまでは、ams から failure が返るので、送り直します
  @tailrec
  def ask(pekko: PekkoPlatform, to: AgentId, tries: Int): String = {
    val got = Promise[AclMessage]()
    val asker =
      PekkoAgent(context => {
        context.send(AclMessage(Performative.Request, Seq(to), "hello"))
        Behaviors.receiveMessage[AclMessage](message => {
          got.success(message)
          Behaviors.stopped
        })
      })
    ContainerTools.await(pekko.spawn(LocalName(s"asker$tries"), asker))
    val reply = ContainerTools.await(got.future)
    if (reply.performative != Performative.Failure || tries == 0) {
      reply.content
    } else {
      Thread.sleep(500)
      ask(pekko, to, tries - 1)
    }
  }
}
