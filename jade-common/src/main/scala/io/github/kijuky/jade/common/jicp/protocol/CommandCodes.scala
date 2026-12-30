// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.protocol

/** プラットフォーム管理（objectId は 0）へのコマンドです。 */
private[jade] enum PlatformCommand(val code: Int) {
  case GetPlatformName extends PlatformCommand(1)
  case AddNode extends PlatformCommand(2)
  case RemoveNode extends PlatformCommand(3)
  case AddReplica extends PlatformCommand(6)
  case RemoveReplica extends PlatformCommand(7)
  case FindSlice extends PlatformCommand(8)
  case FindAllSlices extends PlatformCommand(9)
  case Ping extends PlatformCommand(11)
}

private[jade] object PlatformCommand {
  def of(code: Int): Option[PlatformCommand] =
    values.find(_.code == code)
}

/** ノード（objectId はノードの番号）へのコマンドです。 */
private[jade] enum NodeCommand(val code: Int) {
  case Accept extends NodeCommand(8)
  case PingBlocking extends NodeCommand(9)
  case PingNonBlocking extends NodeCommand(10)
  case PlatformManagerDead extends NodeCommand(16)
}

private[jade] object NodeCommand {
  def of(code: Int): Option[NodeCommand] =
    values.find(_.code == code)
}

/** コマンドへの応答の番号です。 */
private[jade] enum Reply(val code: Int) {
  case Ok extends Reply(1)
  case Error extends Reply(2)
}
