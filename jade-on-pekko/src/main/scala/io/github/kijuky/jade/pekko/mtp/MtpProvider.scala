package io.github.kijuky.jade.pekko.mtp

import io.github.kijuky.jade.common.model.TransportAddress

import scala.concurrent.Future

/** プラットフォームに足す MTP の作り方です。[[io.github.kijuky.jade.pekko.PekkoPlatform.install]] に渡します。 */
trait MtpProvider {

  /** 受け付けを始めて、MTP と、相手に通知するアドレスを返します。 */
  def open(context: MtpContext): Future[(Mtp, TransportAddress)]
}
