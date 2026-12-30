package io.github.kijuky.jade.common.ams

import io.github.kijuky.jade.common.acl.AgentIdentifier
import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.acl.ManagementContent
import io.github.kijuky.jade.common.ams.AmsCodec
import io.github.kijuky.jade.common.ams.ManagementRequest
import io.github.kijuky.jade.common.ams.observation.AgentObserving
import io.github.kijuky.jade.common.ams.observation.Introspection
import io.github.kijuky.jade.common.concurrent.Conditions.*
import io.github.kijuky.jade.common.jicp.protocol.ContainerId
import io.github.kijuky.jade.common.local.AgentControl
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.security.Guard

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** JADE の管理の操作（オントロジー JADE-Agent-Management）に答えます。 */
private[jade] final class JadeManagement(
    placement: AgentPlacement,
    control: Future[AgentControl],
    introspection: Introspection,
    origins: Origins,
    guard: Option[Guard]
)(using ExecutionContext) {
  val lifecycle: AgentLifecycle =
    AgentLifecycle(placement, control, origins, guard)
  val permissions: ManagementPermissions =
    ManagementPermissions(placement, origins, guard)
  private val observing = AgentObserving(placement, introspection)

  /** 監視ツールの、購読の開始と終了です。返事があれば返します。
    *
    * @param notice 購読したツールに送る通知の、宛先などを持つエンベロープです
    */
  def watch(
      message: AclMessage,
      notice: AclMessage,
      platform: => Expression
  ): Option[AclMessage] =
    message.sender.flatMap(tool => {
      message.performative match {
        case Performative.Subscribe =>
          if (permissions.mayManage(message.sender)) {
            introspection.subscribe(tool, notice, platform)
            None
          } else Some(message.reply(Performative.Refuse))
        case Performative.Cancel =>
          introspection.cancel(tool)
          None
        case _ => Some(message.reply(Performative.NotUnderstood))
      }
    })

  /** AMS への `modify` で中断か再開を頼まれていれば、権限を確かめて反映します。拒否するときは `false` です。 */
  def changeState(registry: AmsRegistry, message: AclMessage): Future[Boolean] =
    registry
      .stateChange(message)
      .map((id, to) => {
        def change() =
          lifecycle
            .changeState(id.localName, to)
            .map(_ => true)(using ExecutionContext.parasitic)
        permissions.mayChangeState(message.sender, id.localName, to) && change()
      })
      .getOrElse(Future.successful(true))

  def answer(message: AclMessage): Future[AclMessage] =
    ManagementContent
      .read(message.content)
      .fold(
        problem => {
          Future.successful(message.reply(Performative.NotUnderstood, problem))
        },
        content => {
          ManagementRequest
            .read(content, placement.main)
            .fold(
              Future.successful(
                message.reply(Performative.NotUnderstood, content.operation)
              )
            )(answer(message, content, _))
        }
      )

  private def answer(
      message: AclMessage,
      content: ManagementContent.Request,
      request: ManagementRequest
  ): Future[AclMessage] =
    permissions
      .allows(message.sender, request)
      .flatMap(may => {
        if (!may) {
          val error = ManagementContent.error(content.action, "unauthorised")
          Future.successful(message.reply(Performative.Failure, error))
        } else {
          perform(content, request)
            .recover(_ => None)
            .map(ManagementRequest.reply(message, content, _))
        }
      })

  // 操作に失敗したら、中身が `None` になります
  private def perform(
      content: ManagementContent.Request,
      request: ManagementRequest
  ): Future[Option[String]] = {
    def done(result: Future[Boolean]) =
      result.map(Option.when(_)(ManagementContent.done(content.action)))
    def found(items: Seq[Expression]) =
      Some(ManagementContent.result(content.action, items))
    request match {
      case ManagementRequest.QueryLocations =>
        placement.containers.map(all => found(all.map(AmsCodec.container)))
      case ManagementRequest.QueryAgentsOn(container) =>
        placement
          .agentsOn(container)
          .map(_.flatMap(names => found(names.map(identifier))))
      case ManagementRequest.WhereIs(name) =>
        def located(id: ContainerId) =
          ManagementContent.value(content.action, AmsCodec.container(id))
        placement.containerOf(name).map(_.map(located))
      case ManagementRequest.Create(container, name, className, arguments) =>
        done(lifecycle.create(container, name, className, arguments))
      case ManagementRequest.Kill(name) => done(lifecycle.kill(name))
      case ManagementRequest.KillContainer(container) =>
        done(lifecycle.exit(container))
      case ManagementRequest.Shutdown => done(lifecycle.shutdown())
      case ManagementRequest.InstallMtp(container, address, className) =>
        done(
          placement.elsewhere(_.installMtp(container, address, className))
        )
      case ManagementRequest.UninstallMtp(container, address) =>
        done(placement.elsewhere(_.uninstallMtp(container, address)))
      case ManagementRequest.Relocate(agent, destination, newName) =>
        done(lifecycle.relocate(agent, destination, newName))
      case ManagementRequest.Observe(kind, on, tool, targets) =>
        done(observing.observe(kind, on, tool, targets))
    }
  }

  private def identifier(name: LocalName): Expression =
    AgentIdentifier.write(placement.id(name))
}
