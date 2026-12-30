package io.github.kijuky.jade.pekko.mtp

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress

import scala.concurrent.Future

/** HTTP のほかの、ほかのプラットフォームとの転送（MTP）です。[[MtpProvider]] が作ります。 */
trait Mtp {

  /** このアドレスに送れるかです。 */
  def handles(address: TransportAddress): Boolean

  /** `addresses` を順に試し、どれにも送れなければ、理由を `onFailure` に渡します。呼び出し元は待たせません。 */
  def send(addresses: Seq[TransportAddress], to: AgentId, message: AclMessage)(
      onFailure: String => Unit
  ): Unit

  def close(): Future[Unit]
}
