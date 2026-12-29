package io.github.kijuky.jade.scaladsl

import jade.core.Agent
import jade.core.behaviours.Behaviour
import jade.domain.DFService
import jade.lang.acl.MessageTemplate

import scala.collection.concurrent.TrieMap
import scala.collection.mutable

/** メッセージを待つ Behaviour です。 */
private[scaladsl] trait Receiving {

  /** 待っているメッセージの条件です。 */
  def awaited: MessageTemplate
}

/** 定義を実行する JADE のエージェントです。
  *
  * JADE の起動オプションのようにクラス名でエージェントを指定するときは、引数なしのクラスで継承します。
  */
class JadeAgent(definition: ScalaAgent) extends Agent {

  /** DF に登録しているサービスです。 */
  private[scaladsl] val registered = mutable.Buffer.empty[Service]

  /** いま足している、メッセージを待つ Behaviour です。 */
  private val receiving = TrieMap.empty[Behaviour, MessageTemplate]

  /** `onMessage` などで足した Behaviour が、どれも待っていないメッセージの条件です。 */
  private[scaladsl] val unhandled: MessageTemplate =
    Template.matching(message => {
      !receiving.values.exists(_.`match`(message))
    })

  // override するときは super.addBehaviour(behaviour) を呼びます
  override def addBehaviour(behaviour: Behaviour): Unit = {
    behaviour match {
      case waiting: Receiving => receiving += behaviour -> waiting.awaited
      case _                  => ()
    }
    super.addBehaviour(behaviour)
  }

  // JADE は、終わった Behaviour もこれで外します。override するときは super.removeBehaviour(behaviour) を呼びます
  override def removeBehaviour(behaviour: Behaviour): Unit = {
    super.removeBehaviour(behaviour)
    receiving -= behaviour
  }

  final override protected def setup(): Unit = {
    definition.setup(this)
  }

  // override するときは super.takeDown() を呼びます
  override protected def takeDown(): Unit = {
    if (registered.nonEmpty) DFService.deregister(this)
  }
}
