package io.github.kijuky.jade.wasm

import jade.content.lang.sl.SLCodec
import jade.content.onto.basic.Action
import jade.content.onto.basic.Result
import jade.core.AID
import jade.core.Agent
import jade.core.Location
import jade.domain.FIPANames
import jade.domain.JADEAgentManagement.JADEManagementOntology
import jade.domain.JADEAgentManagement.WhereIsAgentAction
import jade.lang.acl.ACLMessage
import jade.lang.acl.MessageTemplate
import jade.proto.AchieveREInitiator

import java.time.Instant
import java.util.Date
import java.util.UUID
import java.util.concurrent.atomic.AtomicReference
import scala.util.Try

/** エージェントのロケーションです。 */
private enum Whereabouts {
  case At(container: Location)

  /** プラットフォームに居ません。 */
  case Nowhere

  /** メインコンテナーが答えませんでした。 */
  case Unknown
}

private object Whereabouts {
  private val Mark = "wasm-where-is-"

  /** AMS の答え以外のメッセージです。答えは、尋ねた振る舞いが受け取ります。 */
  val others: MessageTemplate =
    MessageTemplate(message => {
      !Option(message.getConversationId).exists(_.startsWith(Mark))
    })

  /** `name` のロケーションを AMS に尋ねます。`answer` は、`agent` のスレッドで呼びます。 */
  def ask(agent: Agent, name: AID, until: Instant)(
      answer: Whereabouts => Unit
  ): Unit = {
    val manager = agent.getContentManager
    manager.registerLanguage(SLCodec(), FIPANames.ContentLanguage.FIPA_SL0)
    manager.registerOntology(JADEManagementOntology.getInstance)
    val action = WhereIsAgentAction()
    action.setAgentIdentifier(name)
    val request = ACLMessage(ACLMessage.REQUEST)
    request.addReceiver(agent.getAMS)
    request.setProtocol(FIPANames.InteractionProtocol.FIPA_REQUEST)
    request.setLanguage(FIPANames.ContentLanguage.FIPA_SL0)
    request.setOntology(JADEManagementOntology.NAME)
    request.setConversationId(s"$Mark${UUID.randomUUID}")
    request.setReplyByDate(Date.from(until))
    manager.fillContent(request, Action(agent.getAMS, action))
    agent.addBehaviour(Asking(agent, request, answer))
  }

  private final class Asking(
      agent: Agent,
      request: ACLMessage,
      answer: Whereabouts => Unit
  ) extends AchieveREInitiator(agent, request) {
    private val found = AtomicReference[Whereabouts](Unknown)

    override protected def handleInform(message: ACLMessage): Unit = {
      Try(agent.getContentManager.extractContent(message)).foreach {
        case result: Result =>
          result.getValue match {
            case location: Location => found.set(At(location))
            case _                  => ()
          }
        case _ => ()
      }
    }

    override protected def handleFailure(message: ACLMessage): Unit = {
      // AMS に届かなかったときも、AMS の名前で FAILURE が届きます
      val undelivered =
        Option(message.getContent).exists(_.contains("MTS-error"))
      if (!undelivered) found.set(Nowhere)
    }

    override def onEnd(): Int = {
      answer(found.get())
      super.onEnd()
    }
  }
}
