// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.main

import io.github.kijuky.jade.common.jicp.protocol.MtpDescriptor
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName

/** 変化が起きた場所です。このコンテナー自身のイベントは、コンテナーの側が通知します。 */
private[jade] enum Origin {
  case Here
  case Elsewhere
}

/** プラットフォームの状態の変化です。 */
private[jade] enum PlatformChange {
  case AgentBorn(id: AgentId, container: ContainerName, origin: Origin)
  case AgentDead(id: AgentId, origin: Origin)
  case ContainerRemoved(name: ContainerName, residents: Seq[LocalName])
  case MtpInstalled(
      descriptor: MtpDescriptor,
      container: ContainerName,
      origin: Origin
  )
  case MtpRemoved(descriptor: MtpDescriptor, container: ContainerName)
}
