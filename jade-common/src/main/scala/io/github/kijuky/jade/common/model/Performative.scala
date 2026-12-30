package io.github.kijuky.jade.common.model

/** FIPA のパフォーマティブです。`wireName` は文字列表現に書く名前です。 */
enum Performative(val wireName: String) {
  case AcceptProposal extends Performative("accept-proposal")
  case Agree extends Performative("agree")
  case Cancel extends Performative("cancel")
  case Cfp extends Performative("cfp")
  case Confirm extends Performative("confirm")
  case Disconfirm extends Performative("disconfirm")
  case Failure extends Performative("failure")
  case Inform extends Performative("inform")
  case InformIf extends Performative("inform-if")
  case InformRef extends Performative("inform-ref")
  case NotUnderstood extends Performative("not-understood")
  case Propagate extends Performative("propagate")
  case Propose extends Performative("propose")
  case Proxy extends Performative("proxy")
  case QueryIf extends Performative("query-if")
  case QueryRef extends Performative("query-ref")
  case Refuse extends Performative("refuse")
  case RejectProposal extends Performative("reject-proposal")
  case Request extends Performative("request")
  case RequestWhen extends Performative("request-when")
  case RequestWhenever extends Performative("request-whenever")
  case Subscribe extends Performative("subscribe")

  /** `case Performative.Request(content) =>` のように、メッセージをパターンマッチします。 */
  def unapply(message: AclMessage): Option[String] =
    Option.when(message.performative == this)(message.content)
}

object Performative {
  def of(wireName: String): Option[Performative] =
    values.find(_.wireName.equalsIgnoreCase(wireName))
}
