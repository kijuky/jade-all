package io.github.kijuky.jade.wasm.common.runtime

import io.github.kijuky.jade.wasm.common.Limits
import scodec.bits.ByteVector

/** WASM のランタイムです。モジュールのロードと実行の方法だけを、ここで切り替えます。
  *
  * どの呼び出しも、問題があれば例外を投げてかまいません。命令、呼び出し、テーブル、メモリの上限は、ランタイムが守ります。時間の上限は呼ぶ側が監視し、過ぎると、動かしているスレッドに割り込みます。
  */
trait WasmRuntime {
  def load(code: ByteVector): WasmModule
}

/** ロードしたモジュールです。ここから、エージェントごとにインスタンスを作ります。 */
trait WasmModule {

  /** インポートするものの、モジュール名と名前です。 */
  def imports: Set[(String, String)]

  /** 公開するものの名前です。 */
  def exports: Set[String]

  /** @param host モジュールに渡す関数です。インポートしない関数が混ざっていてもかまいません */
  def instantiate(host: Seq[HostFunction], limits: Limits): WasmInstance
}

/** モジュールのインスタンスです。同時に 2 つのスレッドからは使いません。 */
trait WasmInstance extends AutoCloseable {
  def memory: WasmMemory

  /** 公開された関数を、`i32` の引数で呼びます。値を返さない関数なら 0 です。命令の数は、呼ぶたびに 0 から数えます。 */
  def call(name: String, arguments: Seq[Int]): Int
}

/** 線形メモリです。範囲の外を指すと例外になります。 */
trait WasmMemory {
  def read(at: Int, length: Int): ByteVector

  def write(at: Int, data: ByteVector): Unit
}

/** モジュールに渡す関数です。引数はすべて `i32` です。 */
final case class HostFunction(
    module: String,
    name: String,
    parameters: Int,
    result: HostFunction.Result,
    run: (WasmMemory, Seq[Int]) => Long
)

object HostFunction {

  /** 返す値の型です。 */
  enum Result {
    case Nothing, I32, I64
  }
}
