package io.github.kijuky.jade.common.security.serialization

import io.github.kijuky.jade.common.security.serialization.SerializationCodes
import io.github.kijuky.jade.common.security.serialization.Serialized

import java.io.DataOutputStream

// 同じ値を指し直す参照は使わず、毎回すべてを書きます
private[jade] final class SerializedWriter(out: DataOutputStream) {
  def write(value: Serialized): Unit = {
    value match {
      case Serialized.Null       => out.writeByte(SerializationCodes.NullCode)
      case Serialized.Text(text) =>
        out.writeByte(SerializationCodes.StringCode)
        out.writeUTF(text)
      case Serialized.Bytes(data) =>
        out.writeByte(SerializationCodes.ArrayCode)
        describe("[B", 0xacf317f8060854e0L, Nil)
        out.writeByte(SerializationCodes.NullCode)
        out.writeInt(data.length)
        out.write(data)
      case Serialized.Items(name, version, items) =>
        out.writeByte(SerializationCodes.ArrayCode)
        describe(name, version, Nil)
        out.writeByte(SerializationCodes.NullCode)
        out.writeInt(items.size)
        items.foreach(write)
      case Serialized.Instance(name, version, fields) =>
        instance(Seq(Serialized.Declared(name, version, fields)))
      case Serialized.Extended(classes)   => instance(classes)
      case Serialized.Integer(number)     => out.writeInt(number)
      case Serialized.LongInteger(number) => out.writeLong(number)
    }
  }

  // クラスの記述は子から親へ、値は親から子へ書きます
  private def instance(classes: Seq[Serialized.Declared]): Unit = {
    out.writeByte(SerializationCodes.ObjectCode)
    val ordered =
      classes.map(declared => {
        // 基本の型を先に、次に参照の型を、それぞれ名前の順で並べます
        declared.copy(fields =
          declared.fields.sortBy((signature, field, _) => {
            (signature.length > 1, field)
          })
        )
      })
    ordered.foreach(declared => {
      describe(
        declared.name,
        declared.version,
        declared.fields.map((signature, field, _) => (signature, field))
      )
    })
    out.writeByte(SerializationCodes.NullCode)
    ordered.reverse
      .flatMap(_.fields)
      .foreach((_, _, value) => write(value))
  }

  private def describe(
      name: String,
      version: Long,
      fields: Seq[(String, String)]
  ): Unit = {
    out.writeByte(SerializationCodes.ClassDescription)
    out.writeUTF(name)
    out.writeLong(version)
    out.writeByte(SerializationCodes.Serializable)
    out.writeShort(fields.size)
    fields.foreach((signature, field) => {
      out.writeByte(signature.head.toInt)
      out.writeUTF(field)
      if (signature.length > 1) write(Serialized.Text(signature))
    })
    // 親クラスの記述は、呼び出し元が続けて書きます
    out.writeByte(SerializationCodes.EndBlock)
  }
}
