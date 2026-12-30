package io.github.kijuky.jade.wasm.common

import io.github.kijuky.jade.wasm.common.runtime.Bounded
import io.github.kijuky.jade.wasm.common.runtime.EndiveRuntime
import scodec.bits.ByteVector

import scala.util.Using

/** 時間によらない上限です。どの環境でも、同じ所で止まります。 */
class LimitsSuite extends munit.FunSuite {
  private val standard = Limits.standard

  private def read(name: String): ByteVector =
    Using.resource(getClass.getResourceAsStream(s"/$name.wasm"))(stream => {
      ByteVector.view(stream.readAllBytes())
    })

  /** `limits` の下で、新しいインスタンスの関数を 1 回呼びます。 */
  private def call(limits: Limits)(
      name: String,
      argument: Int
  ): Either[String, Int] =
    Bounded.run(limits.step)({
      EndiveRuntime
        .load(read("limits"))
        .instantiate(Nil, limits)
        .call(name, Seq(argument))
    })

  /** `cost` 個の命令がちょうど要ることを確かめます。 */
  private def assertCost(name: String, argument: Int, cost: Long): Unit = {
    val enough = standard.copy(instructions = cost)
    val short = standard.copy(instructions = cost - 1)
    assert(call(enough)(name, argument).isRight, s"$name $argument")
    assert(
      call(short)(name, argument).left.exists(_.contains("instructions")),
      s"$name $argument"
    )
  }

  // 数え方はプロトコルの一部です。ほかのホストでも同じ数になります
  test("命令は、プロトコルのとおりに数える") {
    assertCost("loop", 1, 13)
    assertCost("loop", 1000, 5008)
    assertCost("deep", 1, 12)
    assertCost("deep", 100, 99 * 16 + 12)
    // 長さのある命令は、長さの分も数えます
    assertCost("fill", 100, 108)
    assertCost("widen", 7, 11)
  }

  test("呼び出しごとに、命令を数え直す") {
    val limits = standard.copy(instructions = 5008)
    val instance =
      EndiveRuntime.load(read("limits")).instantiate(Nil, limits)
    assertEquals(instance.call("loop", Seq(1000)), 1000)
    assertEquals(instance.call("loop", Seq(1000)), 1000)
  }

  test("呼び出しの深さと、スタックの値の数に上限がある") {
    val depth = standard.calls.depth
    assertEquals(call(standard)("deep", depth), Right(depth))
    assertEquals(
      call(standard)("deep", depth + 1),
      Left(s"nested more than $depth calls")
    )
    // `deep` が 1 段で使うのは、引数の 1 つです
    val narrow = standard.copy(calls = CallLimit(depth, 100))
    assert(call(narrow)("deep", 100).isRight)
    assert(call(narrow)("deep", 101).left.exists(_.contains("100 values")))
  }

  test("テーブルは、上限までしか伸びない") {
    // コンパイラーの作るテーブルと合わせて、2 つあります
    val limits = standard.copy(tables = TableLimit(2, 10))
    assertEquals(call(limits)("widen", 10), Right(0))
    assertEquals(call(limits)("widen", 11), Right(-1))
    assertEquals(call(limits)("widen", -1).left.exists(_.nonEmpty), true)
    // 起動に要るテーブルの数が上限を超えるモジュールは、ロードしません
    assert(call(standard.copy(tables = TableLimit(1, 10)))("loop", 1).isLeft)
  }

  test("プロトコルの範囲の外の機能を使うモジュールは、ロードしない") {
    val refused = Bounded.run(standard.step)(EndiveRuntime.load(read("tail")))
    assert(refused.left.exists(_.contains("RETURN_CALL")), refused)
  }
}
