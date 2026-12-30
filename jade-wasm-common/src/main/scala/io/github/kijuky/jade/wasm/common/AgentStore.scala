package io.github.kijuky.jade.wasm.common

import io.github.kijuky.jade.wasm.common.store.DirectoryStore
import scodec.bits.ByteVector

import java.nio.file.Path

/** エージェントの状態と、移動の段階を残す場所です。プロセスが落ちても、ここから続けます。
  *
  * 1 つの場所は、同時に 1 つの [[WasmHost]] だけが使います。2 つで使うと、同じエージェントが両方で動きます。
  *
  * 別々のエージェントのために、同時に呼ばれることがあります。同じ `key` では、同時に呼ばれません。
  */
trait AgentStore extends AutoCloseable {

  /** 残っているものを、すべて返します。 */
  def read(): Map[String, ByteVector]

  /** `key` の中身を置き換えます。電源が落ちても消えないところまで書いてから返ります。書けなければ例外を投げ、前の中身を残します。
    *
    * @param key 英小文字、数字、`.` だけの名前です
    */
  def write(key: String, data: ByteVector): Unit

  /** 無ければ何もしません。 */
  def remove(key: String): Unit
}

object AgentStore {

  /** `path` のディレクトリーに、1 つずつファイルで残します。無ければ作ります。
    *
    * エージェントの状態をそのまま書くので、ほかの人が読めない場所にしてください。ほかのプロセスが使っていれば、例外を投げます。
    */
  def directory(path: Path): AgentStore =
    DirectoryStore.open(path)
}
