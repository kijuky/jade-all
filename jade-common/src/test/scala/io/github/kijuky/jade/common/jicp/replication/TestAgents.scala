package io.github.kijuky.jade.common.jicp.replication

import io.github.kijuky.jade.common.local.AgentControl
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.local.Topics
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName

import scala.concurrent.Future

/** エージェントの居ないコンテナーです。 */
private[replication] object TestAgents extends LocalAgents {
  override val topics: Topics = Topics()

  override def deliver(message: AclMessage, receiver: AgentId): Boolean =
    false

  override def undeliverable(
      message: AclMessage,
      receiver: AgentId,
      reason: String
  ): Unit = ()

  override def warn(problem: String): Unit = ()

  override def residents: Seq[LocalName] = Nil

  override def publish(event: PlatformEvent): Unit = ()

  override def routeOut(message: AclMessage, receiver: AgentId): Unit = ()

  override def httpAddress: Future[String] = Future.successful("")

  override def control: Future[AgentControl] = Future.never
}
