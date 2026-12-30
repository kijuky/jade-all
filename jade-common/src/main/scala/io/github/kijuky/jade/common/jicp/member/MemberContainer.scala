// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.member

import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.protocol.ContainerId
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.NodeService
import io.github.kijuky.jade.common.jicp.protocol.PlatformCommand
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.jicp.registry.Services
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.local.Registration
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.runtime.Engine
import io.github.kijuky.jade.common.security.Login
import io.github.kijuky.jade.common.security.crypto.Algorithms

import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.Future

/** オリジナルの JADE か、このライブラリのメインコンテナーに参加するコンテナーです。 */
private[jade] final class MemberContainer(
    val platformName: PlatformName,
    self: NodeRef,
    joinedAs: ContainerId,
    link: MainLink,
    transport: JicpLink,
    node: LocalNode,
    local: LocalAgents,
    login: Option[Login]
)(using engine: Engine)
    extends JicpContainer(transport, node) {
  // メインコンテナーが代わると、まれに名前が変わります
  private val container = AtomicReference(joinedAs)

  override def name: ContainerName =
    container.get().name

  /** 元のメインコンテナーが使えないと知らされました。
    *
    * 同じアドレスの通知は、起動し直したメインコンテナーからなので、参加し直します。 違うアドレスは、代わりのメインコンテナーです。
    */
  def managerDead(
      dead: TransportAddress,
      notifying: TransportAddress
  ): Future[Unit] = {
    link.moveTo(notifying)
    if (dead != notifying) Future.unit else rejoin()
  }

  private def rejoin(): Future[Unit] = {
    val previous = container.get()
    val description =
      Value.NodeDescription(
        self.copy(name = previous.name),
        previous,
        login.map(_.credentials)
      )
    for {
      added <-
        link.platformCall(
          PlatformCommand.AddNode,
          description,
          Services.descriptions,
          Value.Flag(false)
        )
      _ =
        added match {
          case Value.Text(renamed) =>
            container.set(previous.copy(name = ContainerName(renamed)))
          case other => sys.error(s"cannot join again: $other")
        }
      residents = local.residents.map(name => AgentId(s"$name@$platformName"))
      _ <- Future.traverse(residents)(started)
      _ <-
        Future.traverse(local.topics.all.filter(mine(residents, _)))(
          subscription(_, true)
        )
    } yield ()
  }

  private def mine(
      residents: Seq[AgentId],
      registration: Registration
  ): Boolean =
    residents.exists(resident => {
      resident.localName.equalsIgnoreCase(registration.agent.localName)
    })

  override def started(id: AgentId): Future[Unit] =
    link.call(
      Verb.AgentBorn,
      Value.Agent(id),
      Value.Container(container.get())
    ).map(_ => ())

  private val security = MemberSecurity(platformName, link, login)

  private val delivery =
    MemberDelivery(link, transport, outboxes, local, login)

  override val secured: Boolean = login.isDefined

  override def keys(algorithms: Algorithms): Future[Option[Array[Byte]]] =
    security.authorityKey

  override def certify(
      localName: LocalName,
      key: Array[Byte]
  ): Future[Array[Byte]] =
    security.certify(localName, key)

  override def publicKey(localName: LocalName): Future[Option[Array[Byte]]] =
    security.publicKey(localName)

  override def maySend(sender: AgentId, receiver: AgentId): Future[Boolean] =
    security.maySend(sender, receiver)

  override def stopped(id: AgentId): Unit = {
    val dead =
      link.call(Verb.AgentDead, Value.Agent(id))
    dead.failed.foreach(error => {
      local.warn(s"cannot report that ${id.name} stopped: $error")
    })
  }

  override def stateChanged(
      localName: LocalName,
      suspended: Boolean
  ): Future[Unit] =
    report(
      if (suspended) Verb.AgentSuspended else Verb.AgentResumed,
      AgentId(s"$localName@$name")
    )

  def report(verb: Verb, id: AgentId): Future[Unit] =
    link.call(verb, Value.Agent(id)).map(_ => ())

  override def subscription(
      registration: Registration,
      registered: Boolean
  ): Future[Unit] =
    link
      .platformCall(
        PlatformCommand.FindAllSlices,
        Value.Text(NodeService.Topics.wire)
      )
      .flatMap(found => {
        val others =
          found match {
            case Value.Many(slices) =>
              slices.collect {
                case Value.Slice(_, other) if other.id != self.id => other
              }
            case _ => Nil
          }
        Future.traverse(others)(tellTopic(_, registration, registered))
      })
      .map(_ => ())

  override def send(message: AclMessage, receiver: AgentId): Unit =
    delivery.send(message, receiver)

  // メインコンテナーのコマンドで閉じた後に、作った側がもう一度閉じても、外れるのは 1 回です
  override def close(): Future[Unit] =
    closing

  private lazy val closing: Future[Unit] = {
    // 先に生存確認へ終了を返すと、メインコンテナーが外した後で、もう一度外すことになります
    val description = Value.NodeDescription(self, container.get(), None)
    for {
      _ <- outboxes.close()
      _ <-
        link
          .platformCall(
            PlatformCommand.RemoveNode,
            description,
            Value.Flag(false)
          )
          .recover(error => local.warn(s"cannot leave: $error"))
      _ = node.exit()
      _ <- transport.close()
    } yield ()
  }
}
