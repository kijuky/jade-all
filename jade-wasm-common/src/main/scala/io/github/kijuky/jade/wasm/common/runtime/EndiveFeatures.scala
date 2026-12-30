package io.github.kijuky.jade.wasm.common.runtime

import io.github.kijuky.jade.wasm.common.Limits
import run.endive.runtime.Instance
import run.endive.runtime.TableInstance
import run.endive.wasm.WasmModule as Parsed
import run.endive.wasm.types.Table

import scala.jdk.CollectionConverters.*

/** モジュールが、プロトコルの認める範囲（WebAssembly 2.0）だけを使っていることを確かめます。
  *
  * Endive は、それより多くの機能を読めます。例外や GC の値は、メモリの上限の外に作られ、末尾呼び出しは、呼び出しの深さで数えられないので、ロードするときに拒否します。
  */
private object EndiveFeatures {

  /** 認める範囲の外にあるものです。 */
  def unsupported(module: Parsed): Option[String] = {
    val types = module.typeSection
    val code = module.codeSection
    val memories = module.memorySection.map(_.memoryCount).orElse(0)
    val onlyFunctions =
      Iterator
        .tabulate(types.subTypeCount)(types.getSubType)
        .forall(kind => Option(kind.compType.funcType).nonEmpty)
    def shared =
      memories > 0 && module.memorySection
        .map(_.getMemory(0).limits.shared)
        .orElse(false)
    val instruction =
      code.functionBodies.iterator
        .flatMap(_.instructions.asScala)
        .map(_.opcode)
        .find(found => !isAllowed(found.opcode))
    Seq(
      "types other than functions" -> !onlyFunctions,
      "exceptions" -> (module.tagSection.map(_.tagCount).orElse(0) > 0),
      "more than one memory" -> (memories > 1),
      "shared memory" -> shared
    ).collectFirst { case (feature, true) => feature }
      .orElse(instruction.map(found => s"the instruction $found"))
  }

  // 命令の番号の範囲です。1.0 の命令、参照型、飽和する変換とバルクメモリ、SIMD の順です
  private def isAllowed(code: Int): Boolean =
    code <= 0x05 || within(code, 0x0b, 0x11) || within(code, 0x1a, 0x1c) ||
      within(code, 0x20, 0xc4) || within(code, 0xd0, 0xd2) ||
      within(code, 0xfc00, 0xfc11) || within(code, 0xfd00, 0xfdff)

  private def within(code: Int, first: Int, last: Int): Boolean =
    code >= first && code <= last
}

/** `limits` の要素の数までしか伸びないテーブルです。伸ばせなければ、`table.grow` は -1 を返します。 */
private final class BoundedTable(table: Table, initial: Int, limits: Limits)
    extends TableInstance(table, initial) {
  override def grow(more: Int, value: Int, instance: Instance): Int =
    if (exceeds(more)) -1 else super.grow(more, value, instance)

  // externref のように、オブジェクトを指す要素のテーブルです
  override def growWithRef(more: Int, ref: Object, instance: Instance): Int =
    if (exceeds(more)) -1 else super.growWithRef(more, ref, instance)

  private def exceeds(more: Int): Boolean =
    Integer.toUnsignedLong(more) + size > limits.tables.elements
}
