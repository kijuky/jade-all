package io.github.kijuky.jade.common.security

import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.PermissionAction
import io.github.kijuky.jade.common.model.UserName

/** JADE-S が確かめる操作を作ります。分からない条件は、付けません。 */
private[jade] object Accesses {

  def platform(action: PermissionAction): Access =
    Access(PermissionKind.Platform, action, Nil)

  def container(action: PermissionAction, owner: Option[UserName]): Access =
    Access(
      PermissionKind.Container,
      action,
      owner.map("container-owner" -> _).toSeq
    )

  def agent(
      action: PermissionAction,
      name: String,
      owner: Option[UserName],
      className: Option[ClassName],
      containerOwner: Option[UserName]
  ): Access =
    Access(
      PermissionKind.Agent,
      action,
      Seq("agent-name" -> name) ++ owner.map("agent-owner" -> _) ++
        className.map("agent-class" -> _) ++
        containerOwner.map("container-owner" -> _)
    )

  def ams(
      action: PermissionAction,
      name: String,
      owner: Option[UserName]
  ): Access =
    Access(
      PermissionKind.Ams,
      action,
      Seq("agent-name" -> name) ++ owner.map("agent-owner" -> _)
    )

  def send(receiver: String, owner: Option[UserName]): Access =
    Access(
      PermissionKind.Message,
      PermissionAction("send-to"),
      Seq("agent-name" -> receiver) ++ owner.map("agent-owner" -> _)
    )
}
