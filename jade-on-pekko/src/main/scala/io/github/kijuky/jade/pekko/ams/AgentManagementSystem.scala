package io.github.kijuky.jade.pekko.ams

import io.github.kijuky.jade.common.ams.AmsCodec
import io.github.kijuky.jade.common.ams.AmsRegistry
import io.github.kijuky.jade.common.ams.JadeManagement
import io.github.kijuky.jade.common.ams.observation.Introspection
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.pekko.AgentContext
import io.github.kijuky.jade.pekko.PekkoAgent
import org.apache.pekko.actor.typed.Behavior
import org.apache.pekko.actor.typed.SupervisorStrategy
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import scala.concurrent.Future

/** `ams` という名前で動かす、AMS（ホワイトページ）のエージェントです。
  *
  * レジストリは、動いているエージェントに、依頼で変えた分を重ねたものです。
  *
  * @param platform プラットフォームの名前
  * @param address HTTP の MTP の URL
  * @param living 動いているエージェントのローカル名
  */
private[pekko] final class AgentManagementSystem(
    platform: PlatformName,
    address: TransportAddress,
    living: () => Future[Seq[String]],
    management: JadeManagement
) {
  private enum Input {
    case Request(message: AclMessage)
    case Answer(message: AclMessage, living: Seq[String])
    case Refused(message: AclMessage)
  }

  private val registry =
    AmsRegistry(platform, address, management.permissions.mayDescribe)

  val agent: PekkoAgent =
    PekkoAgent(context => {
      val behavior =
        Behaviors.setup[AclMessage](setup => {
          val names = setup.spawn(serve(context, Map.empty), "registry")
          Behaviors.receiveMessage[AclMessage](message => {
            message.ontology match {
              case "JADE-Agent-Management" | "jade-mobility-ontology" =>
                management
                  .answer(message)
                  .foreach(context.send)(using setup.executionContext)
              case Introspection.Ontology =>
                val notice = message.reply(Performative.Inform)
                management
                  .watch(
                    message,
                    notice.copy(sender = Some(context.id)),
                    AmsCodec.platform(platform, address)
                  )
                  .foreach(context.send)
              case _ => names ! Input.Request(message)
            }
            Behaviors.same
          })
        })
      // 依頼 1 件の例外で AMS が止まらないように、続けます
      Behaviors.supervise(behavior).onFailure(SupervisorStrategy.resume)
    })

  // レジストリは非同期に集めるので、AclMessage でない入力を受ける子の actor で処理します
  private def serve(
      context: AgentContext,
      changes: AmsRegistry.Changes
  ): Behavior[Input] =
    Behaviors.receive[Input]((actor, input) => {
      input match {
        case Input.Request(message) =>
          // 状態の変更は、実際のエージェントに反映してから答えます
          val ready =
            management.changeState(registry, message)
              .flatMap(allowed => {
                living().map(allowed -> _)(using actor.executionContext)
              })(using actor.executionContext)
          actor.pipeToSelf(ready)(result => {
            val (allowed, names) = result.getOrElse(true -> Nil)
            if (allowed) Input.Answer(message, names)
            else Input.Refused(message)
          })
          Behaviors.same
        case Input.Answer(message, names) =>
          val (next, reply) = registry.answer(changes, names, message)
          context.send(reply)
          serve(context, next)
        case Input.Refused(message) =>
          context.send(registry.unauthorised(message))
          Behaviors.same
      }
    })
}
