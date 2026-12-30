package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.wasm.common.mobility.Automaton
import io.github.kijuky.jade.wasm.common.mobility.Effect
import io.github.kijuky.jade.wasm.common.mobility.Reaction
import io.github.kijuky.jade.wasm.common.mobility.Reason
import jade.core.AID
import jade.core.Agent
import jade.core.NameClashException
import jade.core.behaviours.Behaviour
import jade.core.behaviours.CyclicBehaviour
import jade.core.behaviours.WakerBehaviour

import java.util.concurrent.atomic.AtomicReference
import java.util.logging.Logger
import scala.concurrent.duration.FiniteDuration
import scala.util.Failure
import scala.util.Success
import scala.util.Try

/** `Automaton` を、JADE のエージェントとして動かします。
  *
  * @param create 起動したエージェントから、動かすものを作ります
  */
abstract class AutomatonAgent private[wasm] (
    create: AutomatonAgent => Either[String, Automaton]
) extends Agent
    with Moving {
  private val current = AtomicReference(Option.empty[Automaton])
  private val alarm = AtomicReference(Option.empty[Behaviour])

  final override protected def setup(): Unit = {
    onSetup()
    create(this).fold(
      problem => {
        log(problem)
        doDelete()
      },
      automaton => {
        val mailbox: Behaviour =
          new CyclicBehaviour(this) {
            override def action(): Unit = {
              val message = Option.unless(isPaused)(receive(Whereabouts.others))
              message.flatMap(Option.apply).fold(block())(message => {
                AclConversion
                  .read(message)
                  .fold(log, read => react(_.receive(read)))
              })
            }
          }
        addBehaviour(mailbox)
        perform(automaton.begin)
      }
    )
  }

  final override protected def takeDown(): Unit = {
    onTakeDown()
    current.getAndSet(None).foreach(_.close())
  }

  /** `setup` の最初に呼びます。 */
  private[wasm] def onSetup(): Unit = {}

  private[wasm] def onTakeDown(): Unit = {}

  override private[wasm] def automaton: Option[Automaton] = current.get()

  override private[wasm] def onDeparted(): Unit = {
    current.getAndSet(None).foreach(_.departed())
  }

  override private[wasm] def onStranded(reason: Reason): Unit = {
    react(_.stranded(reason))
    // 待っている間に溜まったメッセージも、受け取り始めます
    doWake()
  }

  private[wasm] def id: AgentId =
    AclConversion.read(getAID)

  private[wasm] def idOf(name: LocalName): AgentId = {
    val aid = AID(name, AID.ISLOCALNAME)
    getAID.getAddressesArray.foreach(aid.addAddresses)
    AclConversion.read(aid)
  }

  private def react(event: Automaton => Reaction): Unit = {
    current.get().foreach(automaton => perform(event(automaton)))
  }

  private def perform(reaction: Reaction): Unit = {
    current.set(Some(reaction.next))
    reaction.effects.foreach {
      case Effect.Send(message)               => post(message)
      case Effect.WakeAfter(delay)            => wakeAfter(delay)
      case Effect.Spawn(name, agent, refused) => spawn(name, agent, refused)
      case Effect.Log(text)                   => log(text)
      case Effect.Carry(dock, until)          => carry(dock, until)
      case Effect.Stop                        => doDelete()
    }
  }

  private def post(message: AclMessage): Unit = {
    // 書かれている送信者は使いません。JADE は、書かれていれば、そのまま送るからです
    val made = Try(AclConversion.write(message.copy(sender = Some(id))))
    made match {
      case Success(message) => send(message)
      case Failure(problem) => log(s"cannot send: $problem")
    }
  }

  private def wakeAfter(delay: FiniteDuration): Unit = {
    val next =
      new WakerBehaviour(this, delay.toMillis) {
        override protected def onWake(): Unit = {
          react(_.wake)
        }
      }
    alarm.getAndSet(Some(next)).foreach(removeBehaviour)
    addBehaviour(next)
  }

  private def spawn(
      name: LocalName,
      agent: Automaton,
      refused: Boolean => Option[AclMessage]
  ): Unit = {
    val started =
      Try(
        getContainerController
          .acceptNewAgent(name, new AutomatonAgent(_ => Right(agent)) {})
          .start()
      )
    started.failed.foreach(problem => {
      log(s"cannot start $name: $problem")
      val taken =
        Option(problem.getCause).exists(_.isInstanceOf[NameClashException])
      refused(taken).foreach(post)
    })
  }

  private[wasm] def log(text: String): Unit = {
    AutomatonAgent.logger.info(s"$getLocalName: $text")
  }
}

private object AutomatonAgent {
  private val logger = Logger.getLogger(classOf[AutomatonAgent].getName)
}
