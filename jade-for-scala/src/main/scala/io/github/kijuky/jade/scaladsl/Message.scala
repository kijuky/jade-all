package io.github.kijuky.jade.scaladsl

import jade.core.AID
import jade.lang.acl.ACLMessage

object Message {

  /** どの項目も設定していないメッセージを作ります。ほかの項目は `with` で始まるメソッドで入れます。 */
  def apply(performative: Performative): ACLMessage =
    ACLMessage(performative.code)

  def apply(performative: Performative, receivers: Seq[AID]): ACLMessage =
    Message(performative).withReceivers(receivers)

  def apply(
      performative: Performative,
      receivers: Seq[AID],
      content: String
  ): ACLMessage =
    Message(performative, receivers).withContent(content)
}
