package io.github.kijuky.jade.pekko.assembly

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.main.MainContainer
import io.github.kijuky.jade.common.jicp.member.MemberJoining
import io.github.kijuky.jade.common.jicp.replication.Snapshot
import io.github.kijuky.jade.common.local.AgentControl
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.security.Guard
import io.github.kijuky.jade.common.security.Login
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.ams.AgentManagementSystem
import io.github.kijuky.jade.pekko.df.DirectoryFacilitator
import io.github.kijuky.jade.pekko.jicp.codec.JicpTransport

import java.time.Clock
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** コンテナーを組み立てます。 */
private[pekko] object PlatformAssembly {

  def standalone(
      scopes: Scopes,
      name: PlatformName,
      http: Endpoint,
      maxSearchResults: Int,
      security: Security
  )(using clock: Clock): Future[PekkoPlatform] = {
    val created =
      PlatformWiring.create(
        scopes,
        (_, _) => Future.successful((name, None)),
        http,
        security,
        identity,
        None
      )
    withServices(created, maxSearchResults)
  }

  def hosting(
      scopes: Scopes,
      name: PlatformName,
      containers: Endpoint,
      httpPort: Port,
      maxSearchResults: Int,
      security: Security,
      restored: Option[Snapshot],
      guard: Option[Guard]
  )(using clock: Clock): Future[PekkoPlatform] = {
    val connect: PlatformWiring.Connect =
      (local, scope) => {
        val bind: JicpLink.Bind =
          JicpTransport.bind(containers, security, local.warn)(_)(using scope)
        MainContainer
          .start(name, containers.host, bind, local, restored, guard)(using
            scope.engine
          )
          .map(container => (name, Some(container)))(using
            scope.system.executionContext
          )
      }
    val created =
      PlatformWiring.create(
        scopes,
        connect,
        Endpoint(containers.host, httpPort),
        security,
        identity,
        guard
      )
    withServices(created, maxSearchResults)
  }

  // FIPA のプラットフォームには AMS と DF が要ります
  private def withServices(
      created: Future[PekkoPlatform],
      maxSearchResults: Int
  )(using clock: Clock): Future[PekkoPlatform] =
    created.flatMap(platform => {
      val ams =
        AgentManagementSystem(
          platform.name,
          platform.address,
          () => platform.agentNames,
          platform.management
        )
      platform
        .spawn(LocalName(AgentName.Ams), ams.agent)
        .flatMap(_ => {
          platform
            .spawn(
              LocalName(DirectoryFacilitator.localName),
              DirectoryFacilitator.agent(maxSearchResults)
            )
        })(using ExecutionContext.parasitic)
        .map(_ => platform)(using ExecutionContext.parasitic)
    })(using ExecutionContext.parasitic)

  def joining(
      scopes: Scopes,
      leader: Endpoint,
      local: Endpoint,
      httpPort: Port,
      security: Security,
      control: AgentControl => AgentControl,
      login: Option[Login]
  )(using clock: Clock): Future[PekkoPlatform] = {
    val connect: PlatformWiring.Connect =
      (agents, scope) => {
        val bind: JicpLink.Bind =
          JicpTransport.bind(local, security, agents.warn)(_)(using scope)
        MemberJoining
          .join(leader, local, agents, login, bind)(using scope.engine)
          .map(container => (container.platformName, Some(container)))(using
            scope.system.executionContext
          )
      }
    login
      .filterNot(found => security.satisfies(found.transport))
      .fold(
        PlatformWiring.create(
          scopes,
          connect,
          Endpoint(local.host, httpPort),
          security,
          control,
          None
        )
      )(_ => {
        Future.failed(IllegalArgumentException(Security.NeedsMutualTls))
      })
  }
}
