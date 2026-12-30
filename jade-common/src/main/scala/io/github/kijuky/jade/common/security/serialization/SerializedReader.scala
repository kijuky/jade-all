package io.github.kijuky.jade.common.security.serialization

import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.security.serialization.SerializationCodes
import io.github.kijuky.jade.common.security.serialization.Serialized

import java.io.DataInputStream
import scala.collection.mutable.ArrayBuffer

private final case class ClassShape(
    name: String,
    version: Long,
    fields: Seq[(Char, String, String)]
)

// 参照の番号は、現れた順に振られます
private[jade] final class SerializedReader(
    in: DataInputStream,
    limit: Int
) {
  private val handles = ArrayBuffer.empty[Serialized | ClassShape]

  private def remember(value: Serialized | ClassShape): Int = {
    handles += value
    handles.size - 1
  }

  def value(depth: Int): Serialized = {
    require(depth < 16, "too deep")
    in.readUnsignedByte() match {
      case SerializationCodes.NullCode  => Serialized.Null
      case SerializationCodes.Reference =>
        handles(in.readInt() - SerializationCodes.FirstHandle) match {
          case found: Serialized => found
          case _: ClassShape     => sys.error("unexpected class reference")
        }
      case SerializationCodes.StringCode =>
        val text = Serialized.Text(in.readUTF())
        remember(text)
        text
      case SerializationCodes.ArrayCode  => array(depth)
      case SerializationCodes.ObjectCode => instance(depth)
      case other => sys.error(s"unsupported code $other")
    }
  }

  private def array(depth: Int): Serialized = {
    val kind = description(depth)
    val at = remember(Serialized.Null)
    val size = in.readInt()
    // 長さは、残りのデータより大きくできません
    require(size >= 0 && size <= limit, "bad size")
    val made =
      if (kind.name == "[B") Serialized.Bytes(in.readNBytes(size))
      else
        Serialized.Items(
          ClassName(kind.name),
          kind.version,
          Seq.fill(size)(value(depth + 1))
        )
    handles(at) = made
    made
  }

  private def instance(depth: Int): Serialized = {
    val kind = description(depth)
    val at = remember(Serialized.Null)
    val fields =
      kind.fields.map((code, field, signature) => {
        val found =
          if (code == 'I') Serialized.Integer(in.readInt())
          else value(depth + 1)
        (signature, field, found)
      })
    val made = Serialized.Instance(ClassName(kind.name), kind.version, fields)
    handles(at) = made
    made
  }

  private def description(depth: Int): ClassShape =
    in.readUnsignedByte() match {
      case SerializationCodes.Reference =>
        handles(in.readInt() - SerializationCodes.FirstHandle) match {
          case found: ClassShape => found
          case _: Serialized     => sys.error("not a class reference")
        }
      case SerializationCodes.ClassDescription =>
        val name = in.readUTF()
        val version = in.readLong()
        val at = remember(Serialized.Null)
        require(
          in.readUnsignedByte() == SerializationCodes.Serializable,
          "unsupported class"
        )
        val fields =
          Seq.fill(in.readUnsignedShort())({
            val code = in.readUnsignedByte().toChar
            require("IL[".contains(code), s"unsupported field $code")
            val field = in.readUTF()
            val signature = if (code == 'I') "I" else value(depth + 1).text
            (code, field, signature)
          })
        require(
          in.readUnsignedByte() == SerializationCodes.EndBlock,
          "unsupported annotation"
        )
        require(
          in.readUnsignedByte() == SerializationCodes.NullCode,
          "unsupported superclass"
        )
        val made = ClassShape(name, version, fields)
        handles(at) = made
        made
      case other => sys.error(s"unsupported class code $other")
    }
}
