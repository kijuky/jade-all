package io.github.kijuky.jade.pekko.wasm

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.pekko.AgentContext
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.wasm.common.AgentCode
import io.github.kijuky.jade.wasm.common.WasmHost
import io.github.kijuky.jade.wasm.common.mobility.Automaton
import io.github.kijuky.jade.wasm.common.mobility.Effect
import io.github.kijuky.jade.wasm.common.mobility.Reaction
import io.github.kijuky.jade.wasm.common.mobility.Reason
import org.apache.pekko.actor.typed.Behavior
import org.apache.pekko.actor.typed.PostStop
import org.apache.pekko.actor.typed.scaladsl.ActorContext
import org.apache.pekko.actor.typed.scaladsl.Behaviors
import org.apache.pekko.actor.typed.scaladsl.TimerScheduler

import scala.concurrent.ExecutionContext

/** WASM のモジュールを、jade-on-pekko のエージェントとして動かします。 */
object WasmAgents {

  /** `code` のエージェントです。`arguments` はモジュールに渡します。 */
  def agent(
      host: WasmHost,
      code: AgentCode,
      arguments: String*
  ): PekkoAgent =
    PekkoAgent(context => {
      host
        .agent(context.id, code, arguments)
        .fold(
          problem => {
            Behaviors.setup[AclMessage](actor => {
              actor.log.warn("{}: {}", context.id.name, problem)
              Behaviors.stopped
            })
          },
          automaton => AutomatonBehavior(automaton, context, None)
        )
    })

  /** 移動してくるエージェントを受け入れる、受け入れエージェントです。`host` の `admission` が許すものだけを、`platform` で起動します。 */
  def dock(platform: PekkoPlatform, host: WasmHost): PekkoAgent =
    PekkoAgent(context => {
      AutomatonBehavior(
        host.dock(context.id, platform.agentId),
        context,
        Some(platform)
      )
    })
}

/** [[Automaton]] を、actor として動かします。 */
private object AutomatonBehavior {

  /** @param platform エージェントを起動する先です。受け入れエージェントだけが使います */
  def apply(
      automaton: Automaton,
      context: AgentContext,
      platform: Option[PekkoPlatform]
  ): Behavior[AclMessage] =
    Behaviors.setup(actor => {
      Behaviors.withTimers(timers => {
        new AutomatonBehavior(context, platform, actor, timers)
          .perform(automaton.begin)
      })
    })
}

private final class AutomatonBehavior(
    context: AgentContext,
    platform: Option[PekkoPlatform],
    actor: ActorContext[AclMessage],
    timers: TimerScheduler[AclMessage]
) {
  // エージェントが受け取れるのは ACL だけなので、タイマーの通知も ACL です。同じインスタンスかどうかで見分けるので、外からは作れません
  private val alarm = AclMessage(Performative.Inform)

  private def running(automaton: Automaton): Behavior[AclMessage] =
    Behaviors
      .receiveMessage[AclMessage](message => {
        perform(
          if (message eq alarm) automaton.wake else automaton.receive(message)
        )
      })
      .receiveSignal { case (_, PostStop) =>
        automaton.close()
        Behaviors.same
      }

  private def perform(reaction: Reaction): Behavior[AclMessage] = {
    reaction.effects.foreach {
      case Effect.Send(message)    => context.send(message)
      case Effect.WakeAfter(delay) =>
        timers.startSingleTimer(alarm, alarm, delay)
      case Effect.Spawn(name, agent, refused) => spawn(name, agent, refused)
      case Effect.Log(text)                   =>
        actor.log.info("{}: {}", context.id.name, text)
      case _: Effect.Carry | Effect.Stop => ()
    }
    if (reaction.effects.contains(Effect.Stop))
      Behaviors.stopped(() => reaction.next.close())
    // 受け入れエージェントは、プラットフォームに 1 つです
    else if (reaction.effects.exists(_.isInstanceOf[Effect.Carry]))
      perform(reaction.next.stranded(Reason.AlreadyPresent))
    else running(reaction.next)
  }

  private def spawn(
      name: LocalName,
      agent: Automaton,
      refused: Boolean => Option[AclMessage]
  ): Unit = {
    platform.foreach(
      _.spawn(name, PekkoAgent(AutomatonBehavior(agent, _, None)))
        .failed
        .foreach(problem => {
          actor.system.log.warn("cannot start {}: {}", name, problem)
          refused(false).foreach(context.send)
        })(using ExecutionContext.parasitic)
    )
  }
}
