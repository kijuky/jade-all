// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.codec

import io.github.kijuky.jade.common.jicp.protocol.HorizontalCommand
import io.github.kijuky.jade.common.jicp.protocol.MessagingRequest
import io.github.kijuky.jade.common.jicp.protocol.NodeService
import io.github.kijuky.jade.common.jicp.protocol.ReplicationRequest
import io.github.kijuky.jade.common.jicp.protocol.Request
import io.github.kijuky.jade.common.jicp.protocol.SecurityRequest
import io.github.kijuky.jade.common.jicp.protocol.UnsupportedRequest
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.security.serialization.SecurityObjects

import scala.PartialFunction

/** [[HorizontalCommand]] を [[Request]] にします。サービスとコマンドの名前を読むのは、ここだけです。 */
private[jade] object RequestDecoder {

  def decode(command: HorizontalCommand): Request =
    known(command)
      .getOrElse(UnsupportedRequest(s"${command.service}/${command.name}"))

  private def known(command: HorizontalCommand): Option[Request] =
    Verb
      .of(command.service, command.name)
      .flatMap(verb => {
        verb.service match {
          case NodeService.AgentManagement =>
            AgentRequestDecoder.management(verb, command.params)
          case NodeService.AgentMobility =>
            AgentRequestDecoder.mobility(verb, command.params)
          case NodeService.Messaging       => messaging(verb, command.params)
          case NodeService.Security        => security(verb, command.params)
          case NodeService.Permission      => permission(verb, command.params)
          case NodeService.MainReplication => replication(verb, command.params)
          case NodeService.Notification | NodeService.Topics |
              NodeService.AddressNotification =>
            None
        }
      })
      // レプリケーションの知らないコマンドは、何もせずに受け付けます
      .orElse(
        Option.when(command.service == NodeService.MainReplication.wire)(
          ReplicationRequest.Ignored
        )
      )

  private def messaging(
      verb: Verb,
      params: Seq[Value]
  ): Option[MessagingRequest] =
    PartialFunction.condOpt((verb, params)) {
      case (
            Verb.RouteOut,
            Seq(
              envelope: Value.Envelope,
              Value.Bytes(payload),
              Value.Agent(receiver),
              Value.Text(address),
              _*
            )
          ) =>
        MessagingRequest.RouteOut(
          envelope,
          payload,
          receiver,
          TransportAddress(address)
        )
      case (
            Verb.NewMtp,
            Seq(Value.Mtp(descriptor), Value.Container(container), _*)
          ) =>
        MessagingRequest.MtpInstalled(descriptor, container.name)
      case (
            Verb.DeadMtp,
            Seq(Value.Mtp(descriptor), Value.Container(container), _*)
          ) =>
        MessagingRequest.MtpRemoved(descriptor, container.name)
      case (Verb.GetAgentLocation, Value.Agent(id) +: _) =>
        MessagingRequest.Locate(id)
      // 経路と別名の通知です
      case (
            Verb.AddRoute | Verb.RemoveRoute | Verb.NewAlias | Verb.DeadAlias |
            Verb.CurrentAliases | Verb.TransferLocalAliases,
            _
          ) =>
        MessagingRequest.Notice
    }

  private def security(
      verb: Verb,
      params: Seq[Value]
  ): Option[SecurityRequest] =
    PartialFunction.condOpt((verb, params)) {
      case (
            Verb.MaySend,
            Seq(Value.Agent(sender), Value.Agent(receiver), _*)
          ) =>
        SecurityRequest.MaySend(sender, receiver)
      case (Verb.AuthorityKey, _) => SecurityRequest.AuthorityKey
      case (
            Verb.Certify,
            Seq(Value.Text(localName), Value.Bytes(key), _*)
          ) =>
        SecurityRequest.Certify(LocalName(localName), key)
      case (Verb.PublicKey, Value.Text(localName) +: _) =>
        SecurityRequest.PublicKey(LocalName(localName))
      case (Verb.CheckAccess, values) =>
        SecurityRequest.CheckAccess(
          values.collect({ case Value.Text(text) => text })
        )
    }

  private def permission(
      verb: Verb,
      params: Seq[Value]
  ): Option[SecurityRequest] =
    PartialFunction.condOpt((verb, params)) {
      case (Verb.OwnershipCertificate, owned +: rest) =>
        SecurityRequest.Ownership(
          principal(owned),
          rest.headOption.flatMap(principal)
        )
    }

  private def replication(
      verb: Verb,
      params: Seq[Value]
  ): Option[ReplicationRequest] =
    PartialFunction.condOpt((verb, params)) {
      case (Verb.GetLabel, _)   => ReplicationRequest.GetLabel
      case (Verb.GetAddress, _) => ReplicationRequest.GetAddress
      case (Verb.AddReplica, Value.Text(replica) +: _) =>
        ReplicationRequest.AddReplica(ContainerName(replica))
      case (
            Verb.FillTable,
            Seq(Value.Agents(agents), Value.Containers(containers), _*)
          ) =>
        ReplicationRequest.FillTable(agents.zip(containers))
      case (
            Verb.BornAgent,
            Value.Agent(id) +: Value.Container(container) +: _
          ) =>
        ReplicationRequest.Born(id, container)
      case (Verb.DeadAgent, Value.Agent(id) +: _) =>
        ReplicationRequest.Dead(id)
      case (
            Verb.MtpAdded,
            Seq(Value.Mtp(mtp), Value.Container(container), _*)
          ) =>
        ReplicationRequest.MtpInstalled(mtp, container.name)
      case (
            Verb.MtpDropped,
            Seq(Value.Mtp(mtp), Value.Container(container), _*)
          ) =>
        ReplicationRequest.MtpRemoved(mtp, container.name)
    }

  private def principal(value: Value): Option[String] =
    value match {
      case Value.Text(found)       => Some(found)
      case Value.Serialized(found) =>
        SecurityObjects.principalName(found.toArray)
      case _ => None
    }
}
