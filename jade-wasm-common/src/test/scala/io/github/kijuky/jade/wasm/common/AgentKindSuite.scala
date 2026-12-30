package io.github.kijuky.jade.wasm.common

/** エージェントの種類の名前の読み書きです。 */
class AgentKindSuite extends munit.FunSuite {
  private val hash = CodeHash("0123456789abcdef" * 4)

  test("書いた名前を、そのまま読める") {
    val kind = AgentKind("example.Echo", "1.2", hash)
    val written = s"example.Echo[runtime=wasm,version=1.2,sha256=$hash]"
    assertEquals(kind.toString, written)
    assertEquals(AgentKind.parse(written), Some(kind))
  }

  test("バージョンは書かなくてもよく、項目の順番は自由") {
    val kind = AgentKind("Echo", "", hash)
    assertEquals(kind.toString, s"Echo[runtime=wasm,sha256=$hash]")
    assertEquals(
      AgentKind.parse(s"Echo[sha256=$hash,runtime=wasm]"),
      Some(kind)
    )
  }

  test("足りない項目や、知らない項目があれば読まない") {
    Seq(
      "Echo",
      "Echo[]",
      s"Echo[sha256=$hash]",
      s"Echo[runtime=jvm,sha256=$hash]",
      "Echo[runtime=wasm]",
      "Echo[runtime=wasm,sha256=ab12]",
      s"Echo[runtime=wasm,sha256=$hash,debug=true]",
      s"Echo[runtime=wasm,sha256=$hash,sha256=$hash]",
      s"Echo[runtime=wasm,sha256=$hash,]"
    ).foreach(source => assertEquals(AgentKind.parse(source), None, source))
  }

  test("書けない文字を含む名前では作れない") {
    intercept[IllegalArgumentException](AgentKind("a,b", "", hash))
    intercept[IllegalArgumentException](AgentKind("a", "1]", hash))
  }
}
