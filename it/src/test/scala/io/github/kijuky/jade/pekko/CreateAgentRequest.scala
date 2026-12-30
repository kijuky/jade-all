package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit

/** AMS に create-agent を頼みます。 */
object CreateAgentRequest {

  /** @param arguments create-agent の項目です
    * @return AMS の返事の種類
    */
  def apply(
      platform: PekkoPlatform,
      arguments: String
  ): Option[Performative] = {
    val answers = LinkedBlockingQueue[Performative]()
    val ams = platform.agentId(LocalName("ams"))
    val content =
      s"((action (agent-identifier :name ${ams.name}) (create-agent $arguments)))"
    val asker =
      PekkoAgent(context => {
        context.send(
          AclMessage(Performative.Request, Seq(ams), content).copy(
            language = "fipa-sl",
            ontology = "JADE-Agent-Management"
          )
        )
        Behaviors.receiveMessage[AclMessage](message => {
          answers.put(message.performative)
          Behaviors.same
        })
      })
    ContainerTools.await(platform.spawn(LocalName("asker"), asker))
    Option(answers.poll(10, TimeUnit.SECONDS))
  }
}
