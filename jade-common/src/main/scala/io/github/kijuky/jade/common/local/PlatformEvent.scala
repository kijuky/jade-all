package io.github.kijuky.jade.common.local

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.TransportAddress

/** プラットフォームで起きたイベントです。AMS を購読している監視ツールに通知します。 */
private[jade] enum PlatformEvent {
  case ContainerAdded(name: ContainerName)
  case ContainerRemoved(name: ContainerName)
  case MtpAdded(address: TransportAddress, container: ContainerName)
  case MtpRemoved(address: TransportAddress, container: ContainerName)
  case AgentBorn(localName: LocalName, container: ContainerName)
  case AgentDead(localName: LocalName)
  case AgentMoved(localName: LocalName, to: ContainerName)
  case AgentSuspended(localName: LocalName)
  case AgentResumed(localName: LocalName)

  /** このコンテナーのエージェントが送りました。 */
  case MessageSent(message: AclMessage)

  /** このコンテナーのエージェントに届きました。 */
  case MessagePosted(message: AclMessage, receiver: AgentId)

  /** 届いたメッセージを、エージェントに渡しました。 */
  case MessageReceived(message: AclMessage, receiver: AgentId)
}
