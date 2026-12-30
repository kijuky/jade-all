package io.github.kijuky.jade.zio.wasm

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.wasm.common.AgentCode
import io.github.kijuky.jade.wasm.common.WasmHost
import io.github.kijuky.jade.wasm.common.mobility.Automaton
import io.github.kijuky.jade.wasm.common.mobility.Effect
import io.github.kijuky.jade.wasm.common.mobility.Reaction
import io.github.kijuky.jade.wasm.common.mobility.Reason
import io.github.kijuky.jade.zio.AgentContext
import io.github.kijuky.jade.zio.ZioAgent
import io.github.kijuky.jade.zio.ZioPlatform
import zio.Duration
import zio.Fiber
import zio.Ref
import zio.Scope
import zio.ZIO

import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.duration.FiniteDuration

/** WASM のモジュールを、jade-on-zio のエージェントとして動かします。 */
object WasmAgents {

  /** 移動してくるエージェントを受け入れる、受け入れエージェントです。`host` の `admission` が許すものだけを、`platform` で起動します。 */
  def dock(platform: ZioPlatform, host: WasmHost): ZioAgent =
    ZioAgent(context => {
      val automaton = host.dock(context.id, platform.agentId)
      Performing.run(automaton, context, Some(platform))
    })

  /** モジュールを動かすエージェントです。始められないときは、起動したエージェントが失敗で終わります。
    *
    * @param arguments モジュールに渡します
    */
  def agent(host: WasmHost, code: AgentCode, arguments: String*): ZioAgent =
    ZioAgent(context => {
      ZIO
        .attemptBlocking(host.agent(context.id, code, arguments))
        .flatMap({
          case Right(automaton) => Performing.run(automaton, context, None)
          case Left(problem)    => ZIO.fail(RuntimeException(problem))
        })
    })
}

private object Performing {

  /** [[Automaton]] を、エージェントのファイバーで動かします。終わると、最後の姿を閉じます。
    *
    * @param platform エージェントを起動する先です。受け入れエージェントだけが使います
    */
  def run(
      automaton: Automaton,
      context: AgentContext,
      platform: Option[ZioPlatform]
  ): ZIO[Scope, Throwable, Unit] =
    for {
      timer <- Ref.make(Option.empty[Fiber[Nothing, Unit]])
      current = AtomicReference(automaton)
      _ <- ZIO.addFinalizer(ZIO.succeedBlocking(current.get().close()))
      _ <- Performing(context, platform, current, timer).start
    } yield ()
}

private final class Performing(
    context: AgentContext,
    platform: Option[ZioPlatform],
    current: AtomicReference[Automaton],
    timer: Ref[Option[Fiber[Nothing, Unit]]]
) {
  // タイマーの通知も、自分のメールボックスに入れます。同じインスタンスかどうかで見分けるので、外からは作れません
  private val alarm = AclMessage(Performative.Inform)

  def start: ZIO[Scope, Throwable, Unit] =
    react(_.begin)
      .flatMap(ZIO.when(_)(next.repeatWhile(_ == true)))
      .unit

  private def next: ZIO[Scope, Throwable, Boolean] =
    context.receive.flatMap(message => {
      react(automaton => {
        if (message eq alarm) automaton.wake else automaton.receive(message)
      })
    })

  /** 続けるなら `true` です。 */
  private def react(
      event: Automaton => Reaction
  ): ZIO[Scope, Throwable, Boolean] =
    // モジュールの呼び出しは、エージェントを止められても終わるまで待つので、最後の姿を取り違えません
    ZIO
      .attemptBlocking({
        val reaction = event(current.get())
        current.set(reaction.next)
        reaction.effects
      })
      .tap(ZIO.foreachDiscard(_)(perform))
      .flatMap(effects => {
        if (effects.contains(Effect.Stop)) ZIO.succeed(false)
        // 受け入れエージェントは、プラットフォームに 1 つです
        else if (effects.exists(_.isInstanceOf[Effect.Carry]))
          react(_.stranded(Reason.AlreadyPresent))
        else ZIO.succeed(true)
      })

  private def perform(effect: Effect): ZIO[Scope, Throwable, Unit] =
    effect match {
      case Effect.Send(message)               => context.send(message)
      case Effect.WakeAfter(delay)            => wakeAfter(delay)
      case Effect.Spawn(name, agent, refused) =>
        val moved =
          ZioAgent(own => Performing.run(agent, own, None))
        ZIO.foreachDiscard(platform)(
          _.spawn(name, moved).catchAll(problem => {
            ZIO.logWarning(s"cannot start $name: $problem") *>
              ZIO.foreachDiscard(refused(false))(context.send)
          })
        )
      case Effect.Log(text) => ZIO.logInfo(s"${context.id.name}: $text")
      case _: Effect.Carry | Effect.Stop => ZIO.unit
    }

  private def wakeAfter(delay: FiniteDuration): ZIO[Scope, Nothing, Unit] =
    for {
      waiting <-
        context
          .remind(alarm)
          .delay(Duration.fromScala(delay))
          .forkScoped
      before <- timer.getAndSet(Some(waiting))
      _ <- ZIO.foreachDiscard(before)(_.interrupt)
    } yield ()
}
