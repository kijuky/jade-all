package io.github.kijuky.jade.wasm.common

import scodec.bits.ByteVector

import java.nio.file.Files
import java.nio.file.Path

/** エージェントのモジュールです。
  *
  * @param name エージェントの種類の名前です。`example.Echo` のように付けます
  * @param version モジュールのバージョンです。人が見分けるためのもので、空でもかまいません
  * @param needs 要る権限です。ここに書かない機能は、使えません
  */
final case class AgentCode(
    name: String,
    version: String,
    bytes: ByteVector,
    needs: Seq[Need]
) {
  val kind: AgentKind = AgentKind(name, version, CodeHash.of(bytes))
}

object AgentCode {
  def read(
      name: String,
      version: String,
      file: Path,
      needs: Need*
  ): AgentCode =
    AgentCode(name, version, ByteVector.view(Files.readAllBytes(file)), needs)
}

/** モジュールのバイト列の SHA-256 を、小文字の 16 進数で書いたものです。モジュールの同一性は、これだけで決めます。 */
opaque type CodeHash <: String = String

object CodeHash {
  def apply(value: String): CodeHash =
    value

  def of(code: ByteVector): CodeHash =
    code.digest("SHA-256").toHex
}

/** エージェントの種類の名前です。`example.Echo[runtime=wasm,version=1.2,sha256=...]` と書きます。
  *
  * JADE の `create-agent` のクラス名に書ける形です。
  */
final case class AgentKind(name: String, version: String, hash: CodeHash) {
  private val versions = Option.when(version.nonEmpty)("version" -> version)

  require(
    (name +: versions.map((_, value) => value).toSeq)
      .forall(_.matches(AgentKind.Word)),
    s"$name $version has characters that a kind cannot have"
  )

  override def toString: String =
    (Seq("runtime" -> AgentKind.Runtime) ++ versions :+ ("sha256" -> hash))
      .map((key, value) => s"$key=$value")
      .mkString(s"$name[", ",", "]")
}

object AgentKind {
  private val Runtime = "wasm"
  private val Word = """[^\s\[\],=]+"""
  private val Written = s"""($Word)\\[(.*)]""".r
  private val Entry = s"""($Word)=($Word)""".r
  private val Hash = "[0-9a-f]{64}"

  /** 知らない項目があれば、読めないことにします。無視すると、求められたものと違うものを動かすからです。 */
  def parse(source: String): Option[AgentKind] =
    source match {
      case Written(name, entries) =>
        val read =
          entries
            .split(",", -1)
            .toSeq
            .collect { case Entry(key, value) => key -> value }
        val values = read.toMap
        val known =
          values.keySet.subsetOf(Set("runtime", "version", "sha256")) &&
            values.size == entries.count(_ == ',') + 1
        for {
          _ <- values.get("runtime").filter(_ == Runtime && known)
          hash <- values.get("sha256").filter(_.matches(Hash))
        } yield AgentKind(name, values.getOrElse("version", ""), CodeHash(hash))
      case _ => None
    }
}
