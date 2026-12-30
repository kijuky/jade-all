package io.github.kijuky.jade.common.local

import io.github.kijuky.jade.common.jicp.protocol.ContainerId
import io.github.kijuky.jade.common.local.Observation
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.Access

import scala.concurrent.Future

/** メインコンテナーから、ほかのコンテナーを操作するインターフェースです。相手が居ないか、拒否されたら false を返します。 */
private[jade] trait ContainerAdmin {

  /** メインコンテナーを含む、すべてのコンテナーです。 */
  def containers: Future[Seq[ContainerId]]

  /** コンテナーに居るエージェントのローカル名です。コンテナーが無ければ `None` です。 */
  def agentsOn(container: ContainerName): Future[Option[Seq[LocalName]]]

  def containerOf(localName: LocalName): Future[Option[ContainerId]]

  def create(
      container: ContainerName,
      id: AgentId,
      className: ClassName,
      arguments: Seq[String]
  ): Future[Boolean]

  def kill(id: AgentId): Future[Boolean]

  /** コンテナー固有の方針が、その操作を許すかを尋ねます。 */
  def permits(
      container: ContainerName,
      user: Option[UserName],
      access: Access
  ): Future[Boolean]

  def suspend(id: AgentId): Future[Boolean]

  def resume(id: AgentId): Future[Boolean]

  def exit(container: ContainerName): Future[Boolean]

  def installMtp(
      container: ContainerName,
      address: TransportAddress,
      className: ClassName
  ): Future[Boolean]

  def uninstallMtp(
      container: ContainerName,
      address: TransportAddress
  ): Future[Boolean]

  /** JADE のコンテナーに居るエージェントを、別のコンテナーに移します。移し始めたら true です。 */
  def move(id: AgentId, to: ContainerName): Future[Boolean]

  /** JADE のコンテナーに居るエージェントを、`newName` でクローンします。 */
  def copy(id: AgentId, to: ContainerName, newName: LocalName): Future[Boolean]

  /** コンテナーに、エージェントの観測を始めさせるか、終えさせます。 */
  def observe(
      container: ContainerName,
      kind: Observation,
      tool: AgentId,
      target: AgentId,
      on: Boolean
  ): Future[Boolean]
}
