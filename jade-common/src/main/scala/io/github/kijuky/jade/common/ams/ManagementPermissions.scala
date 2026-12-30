package io.github.kijuky.jade.common.ams

import io.github.kijuky.jade.common.ams.ManagementRequest
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PermissionAction
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.Access
import io.github.kijuky.jade.common.security.Accesses
import io.github.kijuky.jade.common.security.Guard

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** JADE-S が権限を確かめる操作を、してよいかです。権限を確かめないプラットフォームでは、何でも許します。 */
private[jade] final class ManagementPermissions(
    placement: AgentPlacement,
    origins: Origins,
    guard: Option[Guard]
)(using ExecutionContext) {
  // 移動とクローンの権限は JADE-S に無いので、拒否します
  def allows(
      sender: Option[AgentId],
      request: ManagementRequest
  ): Future[Boolean] =
    guard.fold(Future.successful(true))(found => {
      val user = found.requester(sender)
      request match {
        case ManagementRequest.Create(on, name, className, _) =>
          val agent = name
          val access =
            Accesses.agent(
              PermissionAction("create"),
              found.full(agent),
              user,
              Some(className),
              found.containerOwner(on)
            )
          allowedOn(found, on, user, access).map(may => {
            if (may) user.foreach(found.claim(agent, _))
            may
          })
        case ManagementRequest.Kill(name) =>
          mayTouch(sender, name, PermissionAction("kill"))
        case ManagementRequest.KillContainer(on) =>
          val access =
            Accesses.container(
              PermissionAction("kill"),
              found.containerOwner(on)
            )
          allowedOn(found, on, user, access)
        case ManagementRequest.Shutdown |
            ManagementRequest.InstallMtp(_, _, _) |
            ManagementRequest.UninstallMtp(_, _) |
            ManagementRequest.Observe(_, _, _, _) =>
          Future.successful(mayManage(sender))
        case ManagementRequest.Relocate(_, _, _) => Future.successful(false)
        case ManagementRequest.QueryLocations |
            ManagementRequest.QueryAgentsOn(_) | ManagementRequest.WhereIs(_) =>
          Future.successful(true)
      }
    })

  /** プラットフォーム全体の操作をしてよいかです。停止と、監視、MTP の追加と削除が当たります。
    *
    * 監視はほかのユーザーの本文が読めるので、停止と同じ、プラットフォームの kill の権限で決めます。
    */
  def mayManage(sender: Option[AgentId]): Boolean =
    guard.forall(found => {
      found.allows(
        found.requester(sender),
        Accesses.platform(PermissionAction("kill"))
      )
    })

  /** AMS への `register`、`deregister`、`modify` をしてよいかです。 */
  def mayDescribe(
      sender: Option[AgentId],
      operation: String,
      name: LocalName
  ): Boolean =
    guard.forall(found => {
      val owner = found.ownerOf(name)
      found.allows(
        found.requester(sender),
        Accesses.ams(PermissionAction(operation), found.full(name), owner)
      )
    })

  /** エージェントの中断か再開をしてよいかです。説明の変更を拒否する相手には、状態も変えさせません。 */
  def mayChangeState(
      sender: Option[AgentId],
      name: LocalName,
      suspended: Boolean
  ): Future[Boolean] = {
    val action =
      if (suspended) PermissionAction("suspend") else PermissionAction("resume")
    if (!mayDescribe(sender, "modify", name)) Future.successful(false)
    else mayTouch(sender, name, action)
  }

  // 全体の方針と、エージェントが居るコンテナーの方針の両方が許せば、できます
  private def mayTouch(
      sender: Option[AgentId],
      name: LocalName,
      action: PermissionAction
  ): Future[Boolean] =
    guard.fold(Future.successful(true))(found => {
      placement
        .containerOf(name)
        .flatMap(where => {
          val container = where.fold(placement.main)(_.name)
          val access =
            Accesses.agent(
              action,
              found.full(name),
              found.ownerOf(name),
              origins.get(name).map(_.className),
              found.containerOwner(ContainerName(container))
            )
          allowedOn(
            found,
            ContainerName(container),
            found.requester(sender),
            access
          )
        })
    })

  private def allowedOn(
      found: Guard,
      container: ContainerName,
      user: Option[UserName],
      access: Access
  ): Future[Boolean] =
    if (!found.allows(user, access)) Future.successful(false)
    else placement.permits(container, user, access)
}
