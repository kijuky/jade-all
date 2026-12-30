// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.acl

import io.github.kijuky.jade.common.acl.Expression

/** DF と AMS への依頼と応答の内容（FIPA-SL の FIPA-Agent-Management）の、共通の形です。 */
private[jade] object ManagementContent {

  /** `((action 相手 (操作 引数 ...)))` の依頼です。`action` は、応答にそのまま書き戻します。 */
  final case class Request(
      operation: String,
      arguments: Seq[Expression],
      action: String
  )

  def read(content: String): Either[String, Request] =
    Expression.parse(content).flatMap {
      case Expression.Group(
            Seq(
              action @ Expression.Group(
                Seq(Expression.Atom("action"), _, operation)
              )
            )
          ) =>
        operation match {
          case Expression.Group(Expression.Atom(name) +: arguments) =>
            Right(Request(name, arguments, action.echo))
          case _ => Left("unknown operation")
        }
      case _ => Left("not an action")
    }

  def done(action: String): String =
    Expression.Group(
      Seq(Expression.list("done", Seq(Expression.Verbatim(action))))
    ).render

  def result(action: String, found: Seq[Expression]): String = {
    val items = Expression.list("sequence", found)
    Expression.Group(
      Seq(Expression.list("result", Seq(Expression.Verbatim(action), items)))
    ).render
  }

  /** 結果が 1 つの値の応答です。 */
  def value(action: String, found: Expression): String =
    Expression.Group(
      Seq(Expression.list("result", Seq(Expression.Verbatim(action), found)))
    ).render

  /** `(set 値 ...)` や `(sequence 値 ...)` の値を読みます。 */
  def items(expression: Expression): Seq[Expression] =
    expression match {
      case Expression.Group(_ +: found) => found
      case _                            => Nil
    }

  /** 失敗の内容です。`reason` は `already-registered` などです。 */
  def error(action: String, reason: String): String =
    Expression.Group(
      Seq(Expression.Verbatim(action), Expression.list(reason, Nil))
    ).render

  /** `(名前 :項目 値 ...)` の形の、項目と値の組を読みます。項目の名前は小文字にします。 */
  def fields(expression: Expression): Map[String, Expression] =
    expression match {
      case Expression.Group(_ +: items) =>
        Expression.pairs(items).map(_.toLowerCase -> _).toMap
      case _ => Map.empty
    }
}
