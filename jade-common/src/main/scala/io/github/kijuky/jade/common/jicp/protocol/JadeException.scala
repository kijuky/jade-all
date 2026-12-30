// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.protocol

import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.LocalName
import scodec.bits.ByteVector

import java.io.ByteArrayOutputStream
import java.io.DataOutputStream
import scala.util.Using

/** JADE のコンテナーに返す例外を、Java のシリアライズ形式で書きます。
  *
  * JADE は例外の型で動きを変えるので、オリジナルの型名を使います。JADE に依存しないように、形式どおりに直接書きます。バージョン番号は JADE 4.6.0 の値です。
  */
private[jade] object JadeException {

  // シリアライズ形式の印です。Java Object Serialization Specification にあります
  private val Magic = 0xaced
  private val Version = 5
  private val Null = 0x70
  private val ClassDescription = 0x72
  private val NewObject = 0x73
  private val Text = 0x74
  private val EndBlock = 0x78
  private val Serializable = 0x02

  private val Security = ClassName("jade.security.JADESecurityException")

  /** 同じ名前のエージェントがあります。JADE はこの型のときだけ、元のエージェントを残します。 */
  def nameClash(agent: LocalName): Value =
    write(
      ClassName("jade.core.NameClashException"),
      -5754565520340584168L,
      s"Name-clash $agent already exists"
    )

  /** 権限がありません。 */
  def security(problem: String): Value =
    write(Security, 5873789336675756258L, problem)

  /** プラットフォーム管理のコマンドを、権限が無いので拒否する応答です。JADE は、このコマンドの例外を、シリアライズ形式では読めません。 */
  def unauthorised(problem: String): Command =
    Command.error(Security, problem)

  /** コマンドの対象がありません。 */
  def notFound(problem: String): Value =
    write(
      ClassName("jade.core.NotFoundException"),
      8115366209031325255L,
      problem
    )

  private def write(
      className: ClassName,
      version: Long,
      message: String
  ): Value = {
    val buffer = ByteArrayOutputStream()
    Using.resource(DataOutputStream(buffer))(out => {
      // クラス名、バージョン番号、項目の数までを書きます
      def describe(name: String, uid: Long, fields: Int): Unit = {
        out.writeByte(ClassDescription)
        out.writeUTF(name)
        out.writeLong(uid)
        out.writeByte(Serializable)
        out.writeShort(fields)
      }
      def text(value: String): Unit = {
        out.writeByte(Text)
        out.writeUTF(value)
      }
      out.writeShort(Magic)
      out.writeShort(Version)
      out.writeByte(NewObject)
      describe(className, version, 0)
      out.writeByte(EndBlock)
      describe("java.lang.Exception", -3387516993124229948L, 0)
      out.writeByte(EndBlock)
      describe("java.lang.Throwable", -3042686055658047285L, 1)
      out.writeByte('L')
      out.writeUTF("detailMessage")
      text("Ljava/lang/String;")
      out.writeByte(EndBlock)
      out.writeByte(Null)
      text(message)
    })
    Value.Serialized(ByteVector.view(buffer.toByteArray))
  }
}
