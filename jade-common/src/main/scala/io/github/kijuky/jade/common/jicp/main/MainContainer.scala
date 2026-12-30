// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.main

import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.member.JicpContainer
import io.github.kijuky.jade.common.jicp.member.LocalNode
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.registry.ContainerRegistry
import io.github.kijuky.jade.common.jicp.registry.MemberAdmin
import io.github.kijuky.jade.common.jicp.registry.Membership
import io.github.kijuky.jade.common.jicp.registry.NodeMonitor
import io.github.kijuky.jade.common.jicp.registry.Registry
import io.github.kijuky.jade.common.jicp.registry.Routes
import io.github.kijuky.jade.common.jicp.registry.Services
import io.github.kijuky.jade.common.jicp.replication.Recovery
import io.github.kijuky.jade.common.jicp.replication.Replicas
import io.github.kijuky.jade.common.jicp.replication.Snapshot
import io.github.kijuky.jade.common.jicp.replication.Succession
import io.github.kijuky.jade.common.local.ContainerAdmin
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.local.Registration
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.runtime.Engine
import io.github.kijuky.jade.common.security.Guard

import java.nio.file.Path
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.Promise

/** オリジナルの JADE のコンテナーが参加できる、メインコンテナーです。 */
private[jade] final class MainContainer private (
    platformName: PlatformName,
    host: Host,
    transport: JicpLink,
    node: LocalNode,
    local: LocalAgents,
    restored: Option[Snapshot],
    protected val guard: Option[Guard]
)(using engine: Engine)
    extends JicpContainer(transport, node)
    with MainSecurity {
  private val registry: ContainerRegistry =
    ContainerRegistry(
      directory.containerRemoved,
      restored.fold(Registry())(_.registry)
    )
  private val monitor = NodeMonitor(registry, transport, node)
  private val routes = Routes(registry, transport, local)
  private val mobility = Mobility(registry, transport, local)
  private val recovery = Recovery(platformName, registry, transport, local)
  private val self =
    NodeRef(
      ContainerName.Main,
      node.id,
      platformName,
      Seq(transport.address)
    )

  private val replicas =
    Replicas(platformName, host, self, registry, transport, local)

  private lazy val directory: PlatformDirectory =
    PlatformDirectory(
      registry,
      routes,
      Seq(
        DirectoryListeners.ownership(guard),
        DirectoryListeners.persistence(recovery),
        DirectoryListeners.replication(replicas),
        DirectoryListeners.topics(unsubscribe),
        DirectoryListeners.introspection(local)
      )
    )(using engine.executionContext)

  override val name: ContainerName = ContainerName.Main

  override val admin: Option[ContainerAdmin] =
    Some(MemberAdmin(registry, transport, host))

  override protected val authority: Authority =
    Authority(using engine.executionContext)

  private lazy val delivery =
    RemoteDelivery(registry, transport, outboxes, local, guard)(using
      engine.executionContext
    )

  private lazy val commands =
    MainCommands(
      node,
      local,
      replicas,
      Membership(
        platformName,
        self,
        registry,
        monitor,
        recovery,
        replicas,
        routes,
        local,
        guard,
        tellTopic
      )(using engine.executionContext),
      AgentRequests(local, directory, mobility, guard)(using
        engine.executionContext
      ),
      MessagingRequests(local, directory, registry, host)(using
        engine.executionContext
      ),
      SecurityRequests(guard, authority)(using engine.executionContext)
    )(using engine.executionContext)

  override def started(id: AgentId): Future[Unit] =
    if (!guard.forall(_.born(id.localName, ContainerName.Main)))
      Future.failed(
        SecurityException(s"not authorised to create ${id.localName}")
      )
    else claim(id)

  private def claim(id: AgentId): Future[Unit] =
    directory
      .born(id, ContainerName.Main, Origin.Here)
      .map(claimed => require(claimed, s"${id.localName} already exists"))(using
        engine.executionContext
      )

  override def stopped(id: AgentId): Unit =
    directory.dead(id, Origin.Here)

  override def subscription(
      registration: Registration,
      registered: Boolean
  ): Future[Unit] =
    registry
      .read(_.subscribers)
      .flatMap(Future.traverse(_)(tellTopic(_, registration, registered)))
      .map(_ => ())

  // 終了したエージェントの登録は、JADE のメインコンテナーと同じく、こちらで外して通知します
  private def unsubscribe(localName: LocalName): Unit = {
    local.topics
      .forget(localName)
      .foreach(subscription(_, false).failed.foreach(error => {
        local.warn(s"cannot report that $localName left a topic: $error")
      }))
  }

  /** 引き継いだコンテナーに、メインコンテナーが代わったことを通知して、監視を始めます。 */
  override def takeOver(): Future[Unit] =
    restored.fold(Future.unit)(
      Succession(monitor, replicas, recovery, local)(using
        engine.executionContext
      ).inherit
    )

  override def persist(file: Path): Future[Unit] =
    recovery.persist(file)

  override def mtpInstalled(address: TransportAddress): Unit =
    directory.mtpInstalled(
      Services.iiopMtp(address),
      ContainerName.Main,
      Origin.Here
    )

  override def agentNames: Future[Seq[LocalName]] =
    registry.read(_.agentNames)

  override def send(message: AclMessage, receiver: AgentId): Unit =
    delivery.send(message, receiver)

  override def close(): Future[Unit] =
    outboxes.close().flatMap(_ => {
      node.exit()
      transport.close()
    })

}

private[jade] object MainContainer {

  /** `bind` で JICP のコマンドの受け付けを始めます。`bind` は、コマンドのハンドラーを受け取り、リンクを返します。 */
  def start(
      platformName: PlatformName,
      host: Host,
      bind: JicpLink.Bind,
      local: LocalAgents,
      restored: Option[Snapshot],
      guard: Option[Guard]
  )(using engine: Engine): Future[MainContainer] = {
    given ExecutionContext = engine.executionContext
    val node = LocalNode()
    // 受け付けを始めた直後に届くコマンドは、コンテナーができるまで待たせます
    val ready = Promise[MainContainer]()
    bind(command => ready.future.flatMap(_.commands.handle(command)))
      .map(transport => {
        val container =
          MainContainer(
            platformName,
            host,
            transport,
            node,
            local,
            restored,
            guard
          )
        guard.foreach(found => {
          found.joined(ContainerName.Main, found.owner)
        })
        ready.success(container)
        container
      })
  }
}
