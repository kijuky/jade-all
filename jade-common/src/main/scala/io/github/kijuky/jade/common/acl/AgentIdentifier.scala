// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.acl

import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress

/** `(agent-identifier :name ... :addresses (sequence ...))` の読み書きです。 */
private[jade] object AgentIdentifier {
  def write(id: AgentId): Expression = {
    val addresses =
      Option.when(id.addresses.nonEmpty)(
        ":addresses" -> Expression.list(
          "sequence",
          id.addresses.map(Expression.Atom.apply)
        )
      )
    val resolvers =
      Option.when(id.resolvers.nonEmpty)(
        ":resolvers" -> Expression.list("sequence", id.resolvers.map(write))
      )
    val user =
      id.userSlots.map((key, value) => s":X-$key" -> Expression.Atom(value))
    val values =
      Seq(":name" -> Expression.Atom(id.name)) ++ addresses ++ resolvers ++ user
    Expression.list("agent-identifier", Expression.slots(values))
  }

  /** 名前が無ければ `None` です。 */
  def read(expression: Expression): Option[AgentId] =
    expression match {
      case Expression.Group(_ +: items) =>
        val values =
          Expression
            .pairs(items)
            .map(_.toLowerCase -> _)
            .toMap
        val addresses =
          values.get(":addresses") match {
            case Some(Expression.Group(_ +: urls)) =>
              urls.map(url => TransportAddress(url.text))
            case _ => Nil
          }
        val resolvers =
          values.get(":resolvers") match {
            case Some(Expression.Group(_ +: ids)) => ids.flatMap(read)
            case _                                => Nil
          }
        // ユーザー定義の項目の名前は、大文字と小文字を区別します
        val user =
          Expression
            .pairs(items)
            .collect {
              case (key, value) if key.toLowerCase.startsWith(":x-") =>
                key.drop(3) -> value.text
            }
            .toMap
        values
          .get(":name")
          .map(name => AgentId(name.text, addresses, resolvers, user))
      case _ => None
    }
}
