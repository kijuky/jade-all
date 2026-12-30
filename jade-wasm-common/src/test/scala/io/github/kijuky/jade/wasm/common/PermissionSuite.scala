package io.github.kijuky.jade.wasm.common

import io.github.kijuky.jade.common.model.PlatformName

/** 権限の広さと、相手の確かめ方です。 */
class PermissionSuite extends munit.FunSuite {
  private val anyone = Permission.sendToAnyone
  private val jade =
    Permission.send(Permission.everyoneOn(PlatformName("jade")))
  private val echo = Permission.send("echo@jade")

  test("広い権限は狭い権限を含み、逆は含まない") {
    val widening = Seq(echo, jade, anyone)
    widening.zipWithIndex.foreach((wide, i) => {
      widening.zipWithIndex.foreach((narrow, j) => {
        assertEquals(wide.covers(narrow), i >= j, s"$wide $narrow")
      })
    })
    assert(!anyone.covers(Permission.move("echo@jade")))
  }

  test("広い権限に、AMS と DF は入らない") {
    Seq(anyone, jade).foreach(wide => {
      Seq("ams@jade", "DF@jade", "ams").foreach(name => {
        assert(!wide.covers(Permission.send(name)), s"$wide $name")
      })
    })
    assert(Permission.send("AMS@jade").covers(Permission.send("ams@JADE")))
  }

  test("相手の名前は、大文字と小文字を区別せず、似た名前とは取り違えない") {
    def allowed(granted: Permission, name: String): Boolean =
      granted.covers(Permission.send(name))
    assert(allowed(jade, "Other@JADE"))
    assert(!allowed(jade, "echo@notjade"))
    assert(!allowed(jade, "echo@jade.example"))
    assert(!allowed(echo, "echo2@jade"))
    assert(!allowed(Permission.now, "echo@jade"))
  }
}
