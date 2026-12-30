package io.github.kijuky.jade.common.acl

import io.github.kijuky.jade.common.acl.AclCodec
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.Performative

/** ACL の文字列の読み書きです。 */
class AclCodecSuite extends munit.FunSuite {
  test("書いたものを読み戻せる") {
    assertEquals(
      AclCodec.decode(AclCodec.encode(AclSamples.full)),
      Right(AclSamples.full)
    )
  }

  test("長い本文を読める") {
    val content = "a \"b\" \\ " * 100000
    val message = AclMessage(Performative.Inform).copy(content = content)
    assertEquals(AclCodec.decode(AclCodec.encode(message)), Right(message))
  }

  test("末尾がバックスラッシュの本文を読める") {
    val message = AclMessage(Performative.Inform).copy(content = "C:\\")
    assertEquals(AclCodec.decode(AclCodec.encode(message)), Right(message))
  }

  test("長さを前置した文字列を、バイト数で読む") {
    val source =
      "(inform :content #14\"a \"b\" ) あい :language sl)"
    val message = AclCodec.decode(source).fold(fail(_), identity)

    assertEquals(message.content, "a \"b\" ) あい")
    assertEquals(message.language, "sl")
  }

  test("長さを前置した文字列が足りなければ理由を返す") {
    assert(AclCodec.decode("(inform :content #99\"a)").isLeft)
  }

  test("深すぎる入れ子は理由を返す") {
    val source = "(inform :x " + "(" * 100000 + ")" * 100000 + ")"
    assert(AclCodec.decode(source).isLeft)
  }

  test("壊れたメッセージは理由を返す") {
    Seq("", "(", ")", "inform", "(shout)", "(inform) x").foreach(source => {
      assert(AclCodec.decode(source).isLeft, source)
    })
  }

}
