package io.github.kijuky.jade.zio.mtp

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import zio.Scope
import zio.UIO
import zio.ZIO

/** プラットフォームに足す MTP の作り方です。[[io.github.kijuky.jade.zio.ZioPlatform.install]] に渡します。 */
trait MtpProvider {

  /** 受け付けを始めて、MTP と、相手に通知するアドレスを返します。`Scope` は、プラットフォームを閉じるときに閉じます。
    *
    * @param inbound 届いたメッセージと、その宛先を渡します
    */
  def open(
      inbound: (AclMessage, Seq[AgentId]) => UIO[Unit]
  ): ZIO[Scope, Throwable, (Mtp, TransportAddress)]
}
