package io.github.kijuky.jade.common.security

import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PermissionAction
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.Access
import io.github.kijuky.jade.common.security.Accesses
import io.github.kijuky.jade.common.security.Credentials
import io.github.kijuky.jade.common.security.Realm

import scala.collection.concurrent.TrieMap

/** メインコンテナーが持つ、コンテナーとエージェントの所有者のレジストリと、全体の方針です。
  *
  * @param platform プラットフォームの名前
  */
private[jade] final class Guard(platform: PlatformName, realm: Realm) {
  private val containers = TrieMap.empty[String, UserName]
  private val agents = TrieMap.empty[String, UserName]

  val owner: UserName = realm.owner.user

  /** 起動してよいかを確かめます。 */
  def start(security: Security): Unit = {
    require(security.satisfies(realm.transport), Security.NeedsMutualTls)
    require(
      realm.authenticator.authenticate(realm.owner),
      s"cannot authenticate $owner"
    )
    require(
      allows(Some(owner), Accesses.platform(PermissionAction("create"))) &&
        allows(
          Some(owner),
          Accesses.container(PermissionAction("create"), Some(owner))
        ),
      s"$owner cannot create the platform"
    )
  }

  /** 参加してよいコンテナーなら、その所有者を返します。 */
  def admit(credentials: Option[Credentials]): Option[UserName] =
    credentials
      .filter(realm.authenticator.authenticate)
      .map(_.user)
      .filter(user => {
        allows(
          Some(user),
          Accesses.container(PermissionAction("create"), Some(user))
        )
      })

  def joined(container: ContainerName, user: UserName): Unit = {
    containers.put(container, user)
    ()
  }

  def containerOwner(container: ContainerName): Option[UserName] =
    containers.get(container)

  /** AMS への依頼で起動するエージェントは、依頼したユーザーのものです。所有者がいる名前は、書き換えません。 */
  def claim(localName: LocalName, user: UserName): Unit = {
    agents.putIfAbsent(AgentName.key(localName), user)
    ()
  }

  /** 起動したエージェントが、起動と AMS への登録をしてよいかを確かめて、所有者を覚えます。 */
  def born(localName: LocalName, container: ContainerName): Boolean = {
    val key = AgentName.key(localName)
    val claimed = agents.get(key)
    val user = claimed.orElse(containerOwner(container))
    // AMS への依頼で起動するものは、依頼を受けたときに確かめてあります
    def mayCreate =
      claimed.isDefined || allows(
        user,
        Accesses.agent(
          PermissionAction("create"),
          full(localName),
          user,
          None,
          containerOwner(container)
        )
      )
    val allowed =
      AgentName.isSystem(localName) || mayCreate &&
        allows(
          user,
          Accesses.ams(PermissionAction("register"), full(localName), user)
        )
    if (allowed) user.foreach(agents.put(key, _))
    allowed
  }

  def died(localName: LocalName): Unit = {
    agents.remove(AgentName.key(localName))
    ()
  }

  def ownerOf(localName: LocalName): Option[UserName] =
    agents.get(AgentName.key(localName))

  /** 依頼を送ったユーザーです。ほかのプラットフォームからの依頼は、分かりません。 */
  def requester(sender: Option[AgentId]): Option[UserName] =
    sender
      .filter(_.claims(platform))
      .flatMap(id => ownerOf(id.localName))

  def allows(user: Option[UserName], access: Access): Boolean =
    realm.policy.allows(user, access)

  // AMS と DF は、プラットフォームの一部なので、いつでも送れます
  def maySend(sender: AgentId, receiver: AgentId): Boolean =
    AgentName.isSystem(sender.localName) || allows(
      requester(Some(sender)),
      Accesses.send(full(receiver.localName), ownerOf(receiver.localName))
    )

  def full(localName: LocalName): String =
    s"$localName@$platform"
}
