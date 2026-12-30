// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.protocol

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.TransportAddress

import java.net.URI

/** メインコンテナーの `jicp://ホスト:ポート` の形のアドレスです。 */
private[jade] object ManagerAddress {

  def read(text: TransportAddress): Endpoint = {
    val uri = URI(text)
    Endpoint(Host(uri.getHost), Port(uri.getPort))
  }

  def write(endpoint: Endpoint): TransportAddress =
    TransportAddress(s"jicp://${endpoint.host}:${endpoint.port}")
}
