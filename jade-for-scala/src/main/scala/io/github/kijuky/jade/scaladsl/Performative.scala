package io.github.kijuky.jade.scaladsl

import jade.lang.acl.ACLMessage

/** FIPA のパフォーマティブ（発話行為）です。 */
enum Performative(val code: Int) {
  case AcceptProposal extends Performative(ACLMessage.ACCEPT_PROPOSAL)
  case Agree extends Performative(ACLMessage.AGREE)
  case Cancel extends Performative(ACLMessage.CANCEL)
  case Cfp extends Performative(ACLMessage.CFP)
  case Confirm extends Performative(ACLMessage.CONFIRM)
  case Disconfirm extends Performative(ACLMessage.DISCONFIRM)
  case Failure extends Performative(ACLMessage.FAILURE)
  case Inform extends Performative(ACLMessage.INFORM)
  case InformIf extends Performative(ACLMessage.INFORM_IF)
  case InformRef extends Performative(ACLMessage.INFORM_REF)
  case NotUnderstood extends Performative(ACLMessage.NOT_UNDERSTOOD)
  case Propagate extends Performative(ACLMessage.PROPAGATE)
  case Propose extends Performative(ACLMessage.PROPOSE)
  case Proxy extends Performative(ACLMessage.PROXY)
  case QueryIf extends Performative(ACLMessage.QUERY_IF)
  case QueryRef extends Performative(ACLMessage.QUERY_REF)
  case Refuse extends Performative(ACLMessage.REFUSE)
  case RejectProposal extends Performative(ACLMessage.REJECT_PROPOSAL)
  case Request extends Performative(ACLMessage.REQUEST)
  case RequestWhen extends Performative(ACLMessage.REQUEST_WHEN)
  case RequestWhenever extends Performative(ACLMessage.REQUEST_WHENEVER)
  case Subscribe extends Performative(ACLMessage.SUBSCRIBE)

  /** `case Performative.Request(content) =>` のように、メッセージをパターンマッチします。内容が無ければ空文字列です。 */
  def unapply(message: ACLMessage): Option[String] =
    Option.when(message.getPerformative == code) {
      message.content.getOrElse("")
    }
}

object Performative {
  def of(code: Int): Option[Performative] =
    values.find(_.code == code)
}
