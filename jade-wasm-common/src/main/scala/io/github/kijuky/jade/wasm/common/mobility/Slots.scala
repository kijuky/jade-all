package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.wasm.common.Need
import io.github.kijuky.jade.wasm.common.Permission
import scodec.bits.ByteVector

/** `:項目 値` の並びです。項目の名前は、大文字と小文字を区別しません。 */
private[mobility] final case class Slots(values: Map[String, Expression]) {
  def get(name: String): Option[Expression] =
    values.get(name)

  def text(name: String): Option[String] =
    get(name).map(_.text)

  /** Base64 で書かれたバイト列です。 */
  def bytes(name: String): Option[ByteVector] =
    text(name).flatMap(Slots.decode)
}

private[mobility] object Slots {
  def of(items: Seq[Expression]): Slots =
    Slots(Expression.pairs(items).map(_.toLowerCase -> _).toMap)

  /** `(名前 :項目 値 ...)` の、名前と項目です。 */
  def group(written: Expression): Option[(String, Slots)] =
    written match {
      case Expression.Group(Expression.Atom(head) +: items) =>
        Some(head -> of(items))
      case _ => None
    }

  /** Base64 を読みます。 */
  def decode(base64: String): Option[ByteVector] =
    ByteVector.fromBase64(base64)

  /** 値を、引用符で囲んで書きます。 */
  def write(values: (String, String)*): Seq[Expression] =
    Expression.slots(
      values.map((name, value) => name -> Expression.Quoted(value))
    )
}

/** 同じ種類の項目の一覧です。 */
private[mobility] object Items {
  def write(items: Seq[Expression]): Expression =
    Expression.list("set", items)

  /** 1 つでも読めなければ `None` です。 */
  def read[A](written: Option[Expression])(
      read: Expression => Option[A]
  ): Option[Seq[A]] =
    written.collect { case Expression.Group(_ +: items) => items }.flatMap(
      items => {
        val found = items.flatMap(read)
        Option.when(found.size == items.size)(found)
      }
    )
}

/** 移ってきた会話と、そのときの移動元の名前の一覧の書き方です。 */
private[mobility] object VisitsText {
  def write(visits: Map[ConversationId, String]): Expression =
    Items.write(
      visits.toSeq.map((there, from) => {
        Expression
          .list("visit", Slots.write(":conversation" -> there, ":from" -> from))
      })
    )

  def read(
      written: Option[Expression]
  ): Option[Map[ConversationId, String]] =
    Items.read(written)(visit).map(_.toMap)

  private def visit(written: Expression): Option[(ConversationId, String)] =
    for {
      (_, values) <- Slots.group(written)
      conversation <- values.text(":conversation")
      from <- values.text(":from")
    } yield ConversationId(conversation) -> from
}

/** 会話の ID の一覧の書き方です。 */
private[mobility] object ConversationsText {
  def write(conversations: Set[ConversationId]): Expression =
    Items.write(conversations.toSeq.map(Expression.Quoted.apply))

  def read(written: Option[Expression]): Option[Set[ConversationId]] =
    Items
      .read(written)(item => Some(ConversationId(item.text)))
      .map(_.toSet)
}

/** 要る権限の一覧の書き方です。 */
private[mobility] object NeedsText {
  def write(needs: Seq[Need]): Expression =
    Items.write(
      needs.map(need => {
        Expression.list(
          "need",
          Slots.write(
            ":capability" -> need.permission.capability,
            ":target" -> need.permission.target,
            ":required" -> need.required.toString
          )
        )
      })
    )

  /** 1 つでも読めなければ、全体を読めないことにします。必須のものを見落とさないためです。 */
  def read(written: Option[Expression]): Option[Seq[Need]] =
    written match {
      case None  => Some(Nil)
      case found => Items.read(found)(need)
    }

  private def need(written: Expression): Option[Need] =
    written match {
      case Expression.Group(Expression.Atom("need") +: slots) =>
        val values = Slots.of(slots)
        for {
          capability <- values.text(":capability")
          target = values.text(":target").getOrElse("*")
          required <- values.text(":required").flatMap(_.toBooleanOption)
        } yield Need(Permission(capability, target), required)
      case _ => None
    }
}
