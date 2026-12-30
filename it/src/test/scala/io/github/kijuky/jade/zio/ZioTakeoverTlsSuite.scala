package io.github.kijuky.jade.zio

import io.github.kijuky.jade.pekko.security.TestCertificates

/** コンテナー間を TLS にして、メインコンテナーが止まるとバックアップが引き継ぐことを、オリジナルの JADE で確かめます。 */
class ZioTakeoverTlsSuite extends ZioClusterTools {
  private val jade = JadeNodes(Some(TestCertificates.keyStore))
  private val main = zioMain(jade)
  private val standby = zioStandby(jade)

  test("ZIO のメインから ZIO のバックアップに、TLS のまま引き継ぐ") {
    takesOver(jade)(main, standby)
  }

  test("ZIO のメインから JADE のバックアップに、TLS のまま引き継ぐ") {
    takesOver(jade)(main, jade.backup)
  }

  test("JADE のメインから ZIO のバックアップに、TLS のまま引き継ぐ") {
    takesOver(jade)(jade.main, standby)
  }
}
