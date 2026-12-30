package io.github.kijuky.jade.pekko.interop

import jade.imtp.leap.JICP.BIFEDispatcher
import jade.imtp.leap.JICP.JICPConnection
import jade.imtp.leap.JICP.JICPSConnection
import jade.mtp.TransportAddress

/** 証明書で相手を確かめる TLS で、BackEnd につなぐ FrontEnd の接続の管理です。 */
class JadeTlsDispatcher extends BIFEDispatcher {

  override protected def getConnection(
      address: TransportAddress
  ): JICPConnection =
    JICPSConnection(address, true)
}
