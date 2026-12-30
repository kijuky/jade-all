package io.github.kijuky.jade.original

import jade.content.lang.sl.SLCodec
import jade.content.onto.basic.Action
import jade.core.AID
import jade.core.Agent
import jade.core.behaviours.CyclicBehaviour
import jade.core.behaviours.OneShotBehaviour
import jade.domain.FIPANames
import jade.lang.acl.ACLMessage
import test.common.TestUtility
import test.common.TesterAgent
import test.common.testerAgentControlOntology.Execute
import test.common.testerAgentControlOntology.TestResult
import test.common.testerAgentControlOntology.TesterAgentControlOntology

import scala.util.Try

/** 公式の画面 (`TestSuiteAgent`) の代わりに、1 つのグループの Tester を起動し、全部のテストを頼みます。
  *
  * 引数は、Tester のクラス名、1 件の結果を受け取る関数、終わったときに呼ぶ関数です。
  */
private[original] final class TesterController extends Agent {
  private val codec = SLCodec()
  private val ontology = TesterAgentControlOntology.getInstance()

  override def setup(): Unit =
    getArguments match {
      case Array(
            tester: String,
            report: (TesterResult => Unit) @unchecked,
            finish: (() => Unit) @unchecked
          ) =>
        getContentManager.registerLanguage(codec)
        getContentManager.registerOntology(ontology)
        addBehaviour(Start(tester, finish))
        addBehaviour(Results(report, finish))
      case _ => doDelete()
    }

  private final class Start(tester: String, finish: () => Unit)
      extends OneShotBehaviour {
    def action(): Unit =
      Try(start(tester)).failed.foreach(error => {
        error.printStackTrace()
        finish()
      })
  }

  private def start(tester: String): Unit =
    execute(
      TestUtility.createAgent(
        this,
        "tester",
        tester,
        // 画面から操作するときの引数です。結果を、このエージェントに送ってくれます
        Array[AnyRef]("true", getLocalName),
        getAMS,
        here().getName
      )
    )

  private def execute(tester: AID): Unit = {
    val request = ACLMessage(ACLMessage.REQUEST)
    request.addReceiver(tester)
    request.setLanguage(codec.getName)
    request.setOntology(ontology.getName)
    request.setProtocol(FIPANames.InteractionProtocol.FIPA_REQUEST)
    request.setConversationId("execute")
    getContentManager.fillContent(request, Action(tester, Execute(false)))
    send(request)
  }

  private final class Results(
      report: TesterResult => Unit,
      finish: () => Unit
  ) extends CyclicBehaviour {
    def action(): Unit =
      Option(receive()).fold(block())(receiveResult)

    private def receiveResult(message: ACLMessage): Unit =
      if (message.getConversationId == TesterAgent.TEST_NOTIFICATION)
        getContentManager.extractContent(message) match {
          case result: TestResult => report(TesterResult.of(result))
          case _                  => ()
        }
      // グループが終わると、成否にかかわらず、頼んだメッセージへの応答が届きます
      else if (message.getPerformative != ACLMessage.AGREE) finish()
  }
}
