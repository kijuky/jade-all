// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.acl

import io.github.kijuky.jade.common.acl.Expression

import java.nio.charset.Charset
import scala.annotation.tailrec
import scala.util.parsing.combinator.RegexParsers

/** かっこの式の文法です。
  *
  * @param charset 長さを前置した文字列の、バイト数を数える文字コードです
  */
private[jade] final class ExpressionParser(charset: Charset)
    extends RegexParsers {
  // 引用符の中の空白は値なので、空白は文法で読み飛ばします
  override val skipWhitespace = false

  // 相手から届く式を再帰で読むので、深さを限ってスタックを守ります
  private val MaxDepth = 100

  // 長い本文でスタックがあふれないように、まとめて読みます（++ は後戻りしない指定です）
  private val space = """\s*+""".r
  private val word = """[^\s()"]++""".r ^^ Expression.Atom.apply
  private val plain = """[^"\\]++""".r
  // 後ろに引用符が無ければ、値の末尾の \ と閉じる引用符とみなします
  private val escapedQuote = """\\"(?=[^"]*+")""".r ^^^ "\""
  private val string =
    "\"" ~> rep(escapedQuote | plain | "\\") <~ "\"" ^^
      (parts => Expression.Quoted(parts.mkString))

  // #<バイト数>"<値>。値は、引用符も含めて、そのバイト数だけ読みます（FIPA の SC00070）
  private val prefixed =
    (("#" ~> """\d{1,9}+""".r <~ "\"" ^^ (_.toInt)) >> bytes) ^^
      Expression.Quoted.apply

  private def bytes(length: Int): Parser[String] =
    Parser(input => {
      val source = input.source
      @tailrec
      def end(offset: Int, left: Int): Option[Int] =
        if (left == 0) Some(offset)
        else if (left < 0 || offset >= source.length) None
        else {
          val point = Character.codePointAt(source, offset)
          val size = String(Character.toChars(point)).getBytes(charset).length
          end(offset + Character.charCount(point), left - size)
        }
      end(input.offset, length).fold(Error("bad length", input))(found => {
        val value = source.subSequence(input.offset, found).toString
        Success(value, input.drop(found - input.offset))
      })
    })

  private def group(depth: Int): Parser[Expression] =
    if (depth > MaxDepth) err("nested too deeply")
    else
      "(" ~> space ~> rep(
        item(depth + 1) <~ space
      ) <~ ")" ^^ Expression.Group.apply

  private def item(depth: Int): Parser[Expression] =
    string | prefixed | word | group(depth)

  def read(source: String): Either[String, Expression] =
    parseAll(space ~> group(1) <~ space, source) match {
      case Success(expression, _) => Right(expression)
      case failure: NoSuccess     => Left(failure.msg)
    }
}
