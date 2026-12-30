package io.github.kijuky.jade.pekko.interop.agents

import io.github.kijuky.jade.pekko.interop.JadeRequests
import jade.core.AID
import jade.core.Agent
import jade.core.ContainerID
import jade.core.behaviours.OneShotBehaviour
import jade.domain.FIPAAgentManagement.AMSAgentDescription
import jade.domain.JADEAgentManagement.CreateAgent
import jade.domain.JADEAgentManagement.KillAgent
import jade.domain.JADEAgentManagement.KillContainer

import scala.concurrent.Promise

/** JADE の AMS を通して、別のコンテナーのエージェントを操作し、結果を通知します。
  *
  * @param echo 中断と再開を試す、そのコンテナーのエージェントです
  * @param provider "made" として起動させる、エージェントのクラスです
  */
class JadeAdminAgent(
    container: String,
    echo: String,
    provider: Class[?],
    report: Promise[String]
) extends JadeRequests {
  // アドレスは要らないので、名前だけを入れます
  private def target: ContainerID = {
    val id = ContainerID()
    id.setName(container)
    id
  }

  override def setup(): Unit = {
    registerManagement()
    addBehaviour(new OneShotBehaviour(this) {
      override def action(): Unit = {
        report.success(Seq(suspension, creation, removal, exit).mkString(" "))
      }
    })
  }

  // 止めると返事が無く、再開すると取っておいた依頼に返事があります
  private def suspension: String = {
    state(echo, AMSAgentDescription.SUSPENDED)
    greet(echo)
    val silent = answer(echo, 2000).isEmpty
    state(echo, AMSAgentDescription.ACTIVE)
    val resumed = answer(echo, 10000).getOrElse("none")
    s"suspended=$silent,$resumed"
  }

  private def creation: String = {
    val create = CreateAgent()
    create.setAgentName("made")
    create.setClassName(provider.getName)
    create.addArguments("made")
    create.setContainer(target)
    val done = request(create)
    greet("made")
    val reply = answer("made", 10000).getOrElse("none")
    val unknown = CreateAgent()
    unknown.setAgentName("nothing")
    unknown.setClassName("no.such.Agent")
    unknown.setContainer(target)
    s"created=$done,$reply,${request(unknown)}"
  }

  private def removal: String = {
    val kill = KillAgent()
    kill.setAgent(AID("made", AID.ISLOCALNAME))
    val done = request(kill)
    greet("made")
    val silent = answer("made", 2000).isEmpty
    s"killed=$done,$silent"
  }

  private def exit: String = {
    val kill = KillContainer()
    kill.setContainer(target)
    val done = request(kill)
    doWait(4000)
    greet(echo)
    val silent = answer(echo, 2000).isEmpty
    s"exited=$done,$silent"
  }
}
