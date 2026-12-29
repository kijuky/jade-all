package io.github.kijuky.jade.scaladsl

import jade.core.AID

object Aid {

  /** 同じプラットフォームのエージェントです。プラットフォームが動いているときに使います。 */
  def local(name: String): AID =
    AID(name, AID.ISLOCALNAME)

  /** 別のプラットフォームのエージェントです。`name` は `エージェント@プラットフォーム` の形です。 */
  def global(name: String): AID =
    global(name, Nil)

  def global(name: String, addresses: Seq[String]): AID = {
    val aid = AID(name, AID.ISGUID)
    addresses.foreach(aid.addAddresses)
    aid
  }
}
