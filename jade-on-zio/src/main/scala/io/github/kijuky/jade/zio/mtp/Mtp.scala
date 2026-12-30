package io.github.kijuky.jade.zio.mtp

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import zio.Task

/** ほかのプラットフォームへメッセージを送る MTP です。[[MtpProvider]] で作って、プラットフォームに足します。 */
trait Mtp {

  /** `address` が、この MTP で使う形のアドレスかどうかです。 */
  def handles(address: TransportAddress): Boolean

  /** `address` に送り、届けば完了します。届かなければ、理由で失敗します。
    *
    * 同じ相手への送信は、プラットフォームが 1 通ずつ順に呼びます。
    */
  def send(
      address: TransportAddress,
      to: AgentId,
      message: AclMessage
  ): Task[Unit]
}
