package io.github.kijuky.jade.zio

/** バックアップを 2 つ置いて、2 回引き継ぐことを、オリジナルの JADE で確かめます。 */
class ZioRingSuite extends ZioClusterTools {
  private val jade = JadeNodes(None)
  private val main = zioMain(jade)
  private val standby = zioStandby(jade)

  test("ZIO のメインと ZIO のバックアップ 2 つで、2 回引き継ぐ") {
    takesOver(jade)(main, standby, standby)
  }

  test("ZIO のメインと JADE のバックアップ 2 つで、2 回引き継ぐ") {
    takesOver(jade)(main, jade.backup, jade.backup)
  }

  test("JADE のメインと ZIO のバックアップ 2 つで、2 回引き継ぐ") {
    takesOver(jade)(jade.main, standby, standby)
  }

  test("JADE のバックアップの後ろに ZIO のバックアップを置いて、2 回引き継ぐ") {
    takesOver(jade)(main, jade.backup, standby)
  }

  test("ZIO のバックアップの後ろに JADE のバックアップを置いて、2 回引き継ぐ") {
    takesOver(jade)(main, standby, jade.backup)
  }
}
