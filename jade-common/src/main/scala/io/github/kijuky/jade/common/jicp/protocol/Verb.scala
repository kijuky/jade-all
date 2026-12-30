// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.protocol

/** JADE のコンテナー間のサービスです。 */
private[jade] enum NodeService(val wire: String) {
  case AgentManagement
      extends NodeService("jade.core.management.AgentManagement")
  case Messaging extends NodeService("jade.core.messaging.Messaging")

  /** 権限の確認と鍵の問い合わせです。Pekko のコンテナーの間だけで使います。 */
  case Security extends NodeService("jade.core.security.Security")

  /** JADE-S の権限のサービスです。 */
  case Permission
      extends NodeService("jade.core.security.permission.Permission")
  case Notification extends NodeService("jade.core.event.Notification")
  case AgentMobility extends NodeService("jade.core.mobility.AgentMobility")
  case Topics extends NodeService("jade.core.messaging.TopicManagement")
  case MainReplication
      extends NodeService("jade.core.replication.MainReplication")
  case AddressNotification
      extends NodeService("jade.core.replication.AddressNotification")
}

/** サービスのコマンドです。番号はサービスごとに振られるので、サービスと番号の組で 1 つのコマンドです。 */
private[jade] enum Verb(val service: NodeService, val wire: String) {

  case CreateAgent extends Verb(NodeService.AgentManagement, "1")
  case KillAgent extends Verb(NodeService.AgentManagement, "2")
  case ChangeAgentState extends Verb(NodeService.AgentManagement, "3")
  case AgentBorn extends Verb(NodeService.AgentManagement, "4")
  case AgentDead extends Verb(NodeService.AgentManagement, "5")
  case AgentSuspended extends Verb(NodeService.AgentManagement, "6")
  case AgentResumed extends Verb(NodeService.AgentManagement, "7")
  case ExitContainer extends Verb(NodeService.AgentManagement, "8")

  case DispatchLocally extends Verb(NodeService.Messaging, "1")
  case RouteOut extends Verb(NodeService.Messaging, "2")
  case GetAgentLocation extends Verb(NodeService.Messaging, "3")
  case InstallMtp extends Verb(NodeService.Messaging, "4")
  case UninstallMtp extends Verb(NodeService.Messaging, "5")
  case NewMtp extends Verb(NodeService.Messaging, "6")
  case DeadMtp extends Verb(NodeService.Messaging, "7")
  case AddRoute extends Verb(NodeService.Messaging, "8")
  case RemoveRoute extends Verb(NodeService.Messaging, "9")
  case NewAlias extends Verb(NodeService.Messaging, "10")
  case DeadAlias extends Verb(NodeService.Messaging, "11")
  case CurrentAliases extends Verb(NodeService.Messaging, "12")
  case TransferLocalAliases extends Verb(NodeService.Messaging, "13")

  case MaySend extends Verb(NodeService.Security, "may-send")
  case CheckAccess extends Verb(NodeService.Security, "check-access")
  case AuthorityKey extends Verb(NodeService.Security, "authority-key")
  case Certify extends Verb(NodeService.Security, "certify")
  case PublicKey extends Verb(NodeService.Security, "public-key")

  case OwnershipCertificate extends Verb(NodeService.Permission, "2")

  case SniffOn extends Verb(NodeService.Notification, "1")
  case SniffOff extends Verb(NodeService.Notification, "2")
  case DebugOn extends Verb(NodeService.Notification, "3")
  case DebugOff extends Verb(NodeService.Notification, "4")

  case MoveAgent extends Verb(NodeService.AgentMobility, "3")
  case CopyAgent extends Verb(NodeService.AgentMobility, "4")
  case Prepare extends Verb(NodeService.AgentMobility, "5")
  case TransferIdentity extends Verb(NodeService.AgentMobility, "6")
  case ClonedAgent extends Verb(NodeService.AgentMobility, "8")

  case Register extends Verb(NodeService.Topics, "R")
  case Deregister extends Verb(NodeService.Topics, "D")

  case GetLabel extends Verb(NodeService.MainReplication, "1")
  case GetAddress extends Verb(NodeService.MainReplication, "2")
  case AddReplica extends Verb(NodeService.MainReplication, "3")
  case RemoveReplica extends Verb(NodeService.MainReplication, "4")
  case FillTable extends Verb(NodeService.MainReplication, "5")
  case BornAgent extends Verb(NodeService.MainReplication, "6")
  case DeadAgent extends Verb(NodeService.MainReplication, "7")
  case MtpAdded extends Verb(NodeService.MainReplication, "10")
  case MtpDropped extends Verb(NodeService.MainReplication, "11")
}

private[jade] object Verb {

  private val byName: Map[(String, String), Verb] =
    Verb.values.map(verb => (verb.service.wire, verb.wire) -> verb).toMap

  /** 通信で届いた、サービスとコマンドの名前から引きます。知らないコマンドは `None` です。 */
  def of(service: String, name: String): Option[Verb] =
    byName.get((service, name))
}
