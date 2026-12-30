package io.github.kijuky.jade.common.ams

import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.jicp.protocol.ContainerId
import io.github.kijuky.jade.common.local.ContainerAdmin
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.Access

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** どのエージェントがどのコンテナーに居るかです。
  *
  * @param members ほかのコンテナーの操作です。1 つのコンテナーだけのプラットフォームには、ありません
  * @param living このプラットフォームで動いているエージェントのローカル名
  */
private[jade] final class AgentPlacement(
    platform: PlatformName,
    host: Host,
    living: () => Future[Seq[LocalName]],
    members: Option[ContainerAdmin]
)(using ExecutionContext) {
  val main: ContainerName = ContainerName.Main

  def containers: Future[Seq[ContainerId]] =
    members.fold(
      Future.successful(Seq(ContainerId(ContainerName(main), host)))
    )(_.containers)

  def agentsOn(container: ContainerName): Future[Option[Seq[LocalName]]] =
    members.fold(
      living().map(Option.when(container == main))
    )(_.agentsOn(container))

  def containerOf(name: LocalName): Future[Option[ContainerId]] =
    members.fold(
      living().map(names => {
        val known = names.exists(AgentName.key(_) == AgentName.key(name))
        Option.when(known)(ContainerId(ContainerName(main), host))
      })
    )(_.containerOf(name))

  /** ほかのコンテナーでの操作です。1 つのコンテナーだけなら、失敗にします。 */
  def elsewhere(
      operation: ContainerAdmin => Future[Boolean]
  ): Future[Boolean] =
    members.fold(Future.successful(false))(operation)

  /** `user` が `container` で `access` をしてよいかを、そのコンテナーの方針で確かめます。 */
  def permits(
      container: ContainerName,
      user: Option[UserName],
      access: Access
  ): Future[Boolean] =
    members.fold(Future.successful(true))(_.permits(container, user, access))

  /** このプラットフォームのエージェントの識別子です。 */
  def id(name: LocalName): AgentId =
    AgentId(s"$name@$platform")
}
