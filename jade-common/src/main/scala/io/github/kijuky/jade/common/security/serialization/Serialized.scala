package io.github.kijuky.jade.common.security.serialization

import io.github.kijuky.jade.common.model.ClassName

import java.io.ByteArrayInputStream
import java.io.ByteArrayOutputStream
import java.io.DataInputStream
import java.io.DataOutputStream

/** Java のシリアライズ形式の値です。 */
private[jade] enum Serialized {
  case Null
  case Text(value: String)
  case Bytes(value: Array[Byte])
  case Integer(value: Int)
  case LongInteger(value: Long)

  /** 親クラスを持つクラスの値です。子から親の順に並べます。書くだけで、読めません。 */
  case Extended(classes: Seq[Serialized.Declared])
  case Items(className: ClassName, version: Long, items: Seq[Serialized])
  case Instance(
      className: ClassName,
      version: Long,
      fields: Seq[(String, String, Serialized)]
  )

  def field(name: String): Serialized =
    this match {
      case Instance(_, _, fields) =>
        fields
          .collectFirst({ case (_, `name`, value) => value })
          .getOrElse(Null)
      case _ => Null
    }

  def text: String =
    this match {
      case Text(value) => value
      case _           => ""
    }
}

/** シリアライズの読み書きです。
  *
  * 外から届くデータを `ObjectInputStream` で読むと、任意のクラスを作らされます。ここではクラスを作らずに、値だけを読みます。
  * 対応するのは、JADE-S のエンベロープに現れる形（int と参照のフィールドを持つクラス、byte と参照の配列、文字列）です。
  * フィールドの型は、`I` か、参照の型の署名（`[B` や `Ljava/lang/String;`）で表します。
  */
private[jade] object Serialized {

  /** 親を持つ値の、1 つのクラスの分です。 */
  final case class Declared(
      name: String,
      version: Long,
      fields: Seq[(String, String, Serialized)]
  )

  def write(value: Serialized): Array[Byte] = {
    val bytes = ByteArrayOutputStream()
    val out = DataOutputStream(bytes)
    out.writeInt(SerializationCodes.Magic)
    SerializedWriter(out).write(value)
    out.flush()
    bytes.toByteArray
  }

  /** 読めない形は例外にします。 */
  def read(data: Array[Byte]): Serialized = {
    val in = DataInputStream(ByteArrayInputStream(data))
    require(in.readInt() == SerializationCodes.Magic, "not a serialized object")
    SerializedReader(in, data.length).value(0)
  }
}
