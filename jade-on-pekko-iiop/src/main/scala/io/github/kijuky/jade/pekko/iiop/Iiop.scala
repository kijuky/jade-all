package io.github.kijuky.jade.pekko.iiop

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.pekko.mtp.MtpProvider

/** FIPA の IIOP 転送（SC00075）です。`platform.install(Iiop.at(endpoint))` で足します。 */
object Iiop {

  /** @param at 待ち受けるアドレスです。ポートが [[io.github.kijuky.jade.common.Port.Any]] なら、空いているポートを使います */
  def at(at: Endpoint): MtpProvider =
    context => IiopMtp.open(at, context)
}
