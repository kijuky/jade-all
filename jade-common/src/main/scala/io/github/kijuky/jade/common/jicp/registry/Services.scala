// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.registry

import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.HorizontalCommand
import io.github.kijuky.jade.common.jicp.protocol.MtpDescriptor
import io.github.kijuky.jade.common.jicp.protocol.NodeCommand
import io.github.kijuky.jade.common.jicp.protocol.NodeService
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.NodeId
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.serialization.SecurityObjects
import scodec.bits.ByteVector

/** JADE のコンテナー間のコマンドと、ノードの説明を作ります。 */
private[jade] object Services {

  /** こちらの HTTP の MTP の説明です。クラス名は JADE のものを名乗ります。 */
  def httpMtp(address: TransportAddress): MtpDescriptor =
    MtpDescriptor(
      "fipa.mts.mtp.http.std",
      ClassName("jade.mtp.http.MessageTransportProtocol"),
      Seq(address),
      Seq(address.takeWhile(_ != ':'))
    )

  /** こちらの IIOP の MTP の説明です。 */
  def iiopMtp(address: TransportAddress): MtpDescriptor =
    MtpDescriptor(
      "fipa.mts.mtp.iiop.std",
      ClassName("jade.mtp.iiop.MessageTransportProtocol"),
      Seq(address),
      Seq("IOR", "corbaloc")
    )

  val MainSlice = "$$$Main-Slice$$$"

  /** ノードを登録するときに名乗るサービスです。 */
  val descriptions: Value =
    describe(
      Seq(
        NodeService.AgentManagement,
        NodeService.Messaging,
        NodeService.Topics
      )
    )

  /** バックアップのメインコンテナーに通知する、ノードのサービスです。
    *
    * @param main メインコンテナーか、そのバックアップかどうかです
    * @param topical トピックの登録を受けるかどうかです
    */
  def replicated(main: Boolean, topical: Boolean): Value = {
    val replication =
      Seq(NodeService.MainReplication, NodeService.AddressNotification)
    describe(
      Seq(NodeService.AgentManagement, NodeService.Messaging) ++
        replication.filter(_ => main) ++
        Seq(NodeService.Topics).filter(_ => topical)
    )
  }

  /** バックアップのメインコンテナーのサービスです。 */
  val standbyDescriptions: Value =
    describe(Seq(NodeService.Topics, NodeService.MainReplication))

  /** 名乗った `services` に `service` があれば `true` です。 */
  def provides(services: Option[Value], service: NodeService): Boolean =
    services.exists({
      case Value.Many(found) =>
        found.exists({
          case Value.Service(name, _) => name == service.wire
          case _                      => false
        })
      case _ => false
    })

  private def describe(services: Seq[NodeService]): Value =
    Value.Many(
      services.map(service => {
        Value.Service(service.wire, s"${service.wire}Service")
      })
    )

  def proxyClass(service: String): String =
    s"${service}Proxy"

  /** 相手のコンテナーに、エージェントへの配送を頼むコマンドです。 */
  def dispatch(node: NodeId, message: AclMessage, receiver: AgentId): Command =
    horizontal(
      node,
      Verb.DispatchLocally,
      Value.Agent(message.sender.getOrElse(receiver)),
      Value.Message(message),
      Value.Agent(receiver)
    )

  /** `sender` の所有者が `owner` であることを添えて、配送するコマンドにします。 */
  def sentBy(command: Command, sender: String, owner: UserName): Command =
    command.copy(params =
      command.params.map({
        case Value.Horizontal(found) =>
          val requester = (
            Value.Serialized(
              ByteVector(SecurityObjects.principal(UserName(sender)))
            ),
            Value.Serialized(
              ByteVector(SecurityObjects.ownership(sender, owner))
            )
          )
          Value.Horizontal(found.copy(requester = Some(requester)))
        case other => other
      })
    )

  def horizontal(
      nodeId: NodeId,
      verb: Verb,
      params: Value*
  ): Command = {
    val command =
      HorizontalCommand(verb.service.wire, verb.wire, params, None)
    Command(NodeCommand.Accept.code, nodeId, Seq(Value.Horizontal(command)))
  }
}
