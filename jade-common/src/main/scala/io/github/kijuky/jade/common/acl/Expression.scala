// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.acl

import java.nio.charset.Charset
import java.nio.charset.StandardCharsets

/** 文字列表現の、かっこで入れ子になった形です。 */
private[jade] enum Expression {
  case Atom(raw: String)

  /** 引用符で囲まれた文字列です。数と区別するために、語と分けます。読むときだけ現れます。 */
  case Quoted(raw: String)
  case Group(items: Seq[Expression])

  /** 書き出すときだけ使う、整え済みの文字列です。読むと現れません。 */
  case Verbatim(source: String)

  /** 書き出します。語にできない値は、引用符で囲みます。 */
  def render: String =
    this match {
      case Atom(raw)        => Expression.word(raw)
      case Quoted(raw)      => Expression.quoted(raw)
      case Group(items)     => items.map(_.render).mkString("(", " ", ")")
      case Verbatim(source) => source
    }

  /** 読んだ式を、語と引用符の区別を保ったまま書き戻します。相手が数と文字列を取り違えないようにします。 */
  def echo: String =
    this match {
      case Atom(raw)    => raw
      case Group(items) => items.map(_.echo).mkString("(", " ", ")")
      case other        => other.render
    }

  /** 値として読みます。かっこの式は、そのままの文字列に戻します。 */
  def text: String =
    this match {
      case Atom(raw)        => raw
      case Quoted(raw)      => raw
      case Group(items)     => items.map(_.text).mkString("(", " ", ")")
      case Verbatim(source) => source
    }
}

private[jade] object Expression {

  /** `(名前 項目 ...)` の形を作ります。 */
  def list(head: String, items: Seq[Expression]): Expression =
    Group(Atom(head) +: items)

  /** `:項目 値` の並びを作ります。 */
  def slots(values: Iterable[(String, Expression)]): Seq[Expression] =
    values.toSeq.flatMap((name, value) => Seq(Atom(name), value))

  /** `:項目 値` の並びを読みます。項目の名前は、書かれたとおりです。 */
  def pairs(items: Seq[Expression]): Seq[(String, Expression)] =
    items
      .grouped(2)
      .collect { case Seq(Atom(name), value) => name -> value }
      .toSeq
  private def word(value: String): String = {
    val isWord =
      value.nonEmpty && !"#0123456789-".contains(value.head) &&
        value.forall(c => c > ' ' && c != '"' && c != '(' && c != ')')
    if (isWord) value else quoted(value)
  }

  def quoted(value: String): String =
    value.replace("\"", "\\\"").mkString("\"", "", "\"")

  def parse(source: String): Either[String, Expression] =
    parse(source, StandardCharsets.UTF_8)

  def parse(source: String, charset: Charset): Either[String, Expression] =
    ExpressionParser(charset).read(source)
}
