package io.github.kijuky.jade.common.ams

import io.github.kijuky.jade.common.acl.AgentIdentifier
import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.acl.ManagementContent
import io.github.kijuky.jade.common.local.Observation
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.TransportAddress

import scala.PartialFunction

/** JADE-Agent-Management の依頼です。文字列の項目を読むのは、ここだけです。 */
private[jade] enum ManagementRequest {
  case QueryLocations
  case QueryAgentsOn(container: ContainerName)
  case WhereIs(name: LocalName)
  case Create(
      container: ContainerName,
      name: LocalName,
      className: ClassName,
      arguments: Seq[String]
  )
  case Kill(name: LocalName)
  case KillContainer(container: ContainerName)
  case Shutdown
  case InstallMtp(
      container: ContainerName,
      address: TransportAddress,
      className: ClassName
  )
  case UninstallMtp(container: ContainerName, address: TransportAddress)

  /** 移動かクローンです。`newName` があればクローンです。 */
  case Relocate(
      agent: Option[AgentId],
      destination: ContainerName,
      newName: Option[LocalName]
  )
  case Observe(
      kind: Observation,
      on: Boolean,
      tool: Option[AgentId],
      targets: Seq[AgentId]
  )
}

private[jade] object ManagementRequest {

  /** 操作の結果の返事です。中身が無ければ、操作に失敗したことを返します。 */
  def reply(
      message: AclMessage,
      request: ManagementContent.Request,
      content: Option[String]
  ): AclMessage =
    content.fold(
      message.reply(
        Performative.Failure,
        ManagementContent.error(request.action, "internal-error")
      )
    )(message.reply(Performative.Inform, _))

  /** 知らない操作は `None` です。 */
  def read(
      request: ManagementContent.Request,
      main: ContainerName
  ): Option[ManagementRequest] = {
    val fields =
      Expression.pairs(request.arguments).map(_.toLowerCase -> _).toMap
    def text(name: String) = fields.get(name).fold("")(_.text)
    def agent(name: String) = fields.get(name).flatMap(AgentIdentifier.read)
    def agentName(name: String) =
      agent(name).fold(LocalName(""))(_.localName)
    def agents(name: String) =
      fields
        .get(name)
        .fold(Nil)(ManagementContent.items)
        .flatMap(AgentIdentifier.read)
    def container(name: String) =
      fields
        .get(name)
        .flatMap(ManagementContent.fields(_).get(":name"))
        .fold(main)(_.text)
    def observe(kind: Observation, on: Boolean) = {
      val (toolSlot, targetsSlot) =
        kind match {
          case Observation.Sniff => (":sniffer", ":sniffed-agents")
          case Observation.Debug => (":debugger", ":debugged-agents")
        }
      Observe(kind, on, agent(toolSlot), agents(targetsSlot))
    }
    def relocate(copying: Boolean) = {
      val description =
        fields
          .get(":mobile-agent-description")
          .fold(Map.empty)(ManagementContent.fields)
      val to =
        description
          .get(":destination")
          .flatMap(ManagementContent.fields(_).get(":name"))
          .fold("")(_.text)
      Relocate(
        description.get(":name").flatMap(AgentIdentifier.read),
        ContainerName(to),
        Option.when(copying)(LocalName(text(":new-name")))
      )
    }
    PartialFunction.condOpt(request.operation) {
      case "query-platform-locations" => QueryLocations
      case "query-agents-on-location" =>
        QueryAgentsOn(ContainerName(container(":location")))
      case "where-is-agent" => WhereIs(agentName(":agent-identifier"))
      case "create-agent"   =>
        val arguments =
          fields.get(":arguments").fold(Nil)(ManagementContent.items)
        Create(
          ContainerName(container(":container")),
          AgentId(text(":agent-name")).localName,
          ClassName(text(":class-name")),
          arguments.map(_.text)
        )
      case "kill-agent"     => Kill(agentName(":agent"))
      case "kill-container" =>
        KillContainer(ContainerName(container(":container")))
      case "shutdown-platform" => Shutdown
      case "install-mtp"       =>
        InstallMtp(
          ContainerName(container(":container")),
          TransportAddress(text(":address")),
          ClassName(text(":class-name"))
        )
      case "uninstall-mtp" =>
        UninstallMtp(
          ContainerName(container(":container")),
          TransportAddress(text(":address"))
        )
      case "move-agent"  => relocate(false)
      case "clone-agent" => relocate(true)
      case "sniff-on"    => observe(Observation.Sniff, true)
      case "sniff-off"   => observe(Observation.Sniff, false)
      case "debug-on"    => observe(Observation.Debug, true)
      case "debug-off"   => observe(Observation.Debug, false)
    }
  }
}
