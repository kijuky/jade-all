package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.Performative
import org.apache.pekko.actor.typed.scaladsl.Behaviors

/** クラス名を指定して起動するテストの相手です。 */
class EchoProvider extends PekkoAgentProvider {
  override def agent(arguments: Seq[String]): PekkoAgent =
    PekkoAgent(context => {
      Behaviors
        .receiveMessage[AclMessage](message => {
          val content = s"${arguments.mkString}:${message.content}"
          context.send(message.reply(Performative.Inform, content))
          Behaviors.same
        })
    })
}
