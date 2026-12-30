package io.github.kijuky.jade.wasm.common.mobility

import io.github.kijuky.jade.common.acl.AclCodec
import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.wasm.common.AgentKind
import scodec.bits.ByteVector

import java.nio.charset.StandardCharsets

/** `:content` の、かっこの式の読み書きです。 */
private[mobility] object HandoffContent {
  def write(handoff: Handoff): String =
    handoff match {
      case Handoff.Move(name, identity, kind, needs, abi, codeSize, dataSize) =>
        list(
          "move",
          ":name" -> name,
          ":identity" -> identity,
          ":kind" -> kind.toString,
          ":abi" -> abi,
          ":code-size" -> codeSize.toString,
          ":data-size" -> dataSize.toString
        )(Expression.slots(Seq(":needs" -> NeedsText.write(needs))))
      case Handoff.Agreed(needed) =>
        expression("move", ":code" -> (if (needed) "needed" else "held"))
      case Handoff.Create(data, code) =>
        val values =
          Seq(":data" -> data.toBase64) ++ code.map(":code" -> _.toBase64)
        expression("create", values*)
      case Handoff.Created            => expression("created")
      case Handoff.Transfer           => expression("transfer")
      case Handoff.Transferred        => expression("transferred")
      case Handoff.Cancelled          => expression("move")
      case Handoff.Returned           => expression("returned")
      case Handoff.Refused(reason)    => written(reason)
      case Handoff.Failed(reason)     => written(reason)
      case Handoff.Forwarded(message) =>
        val source = AclCodec.encode(message).getBytes(StandardCharsets.UTF_8)
        expression("message", ":acl" -> ByteVector.view(source).toBase64)
    }

  private def expression(head: String, values: (String, String)*): String =
    list(head, values*)(Nil)

  private def list(head: String, values: (String, String)*)(
      more: Seq[Expression]
  ): String =
    Expression.list(head, Slots.write(values*) ++ more).render

  private def written(reason: Reason): String =
    Expression.list("reason", Seq(Expression.Atom(reason))).render

  def reason(message: AclMessage): Option[Reason] =
    items(message).collect { case ("reason", Seq(word)) => Reason(word.text) }

  def read(message: AclMessage): Option[Handoff] =
    items(message).flatMap((head, slots) => {
      val values = Slots.of(slots)
      (message.performative, head) match {
        case (Performative.Request, "move")     => move(values)
        case (Performative.Request, "create")   => create(values)
        case (Performative.Request, "transfer") => Some(Handoff.Transfer)
        case (Performative.Request, "returned") => Some(Handoff.Returned)
        case (Performative.Agree, "move")       =>
          Some(Handoff.Agreed(!values.text(":code").contains("held")))
        case (Performative.Inform, "created")     => Some(Handoff.Created)
        case (Performative.Inform, "transferred") => Some(Handoff.Transferred)
        case (Performative.Cancel, "move")        => Some(Handoff.Cancelled)
        case (Performative.Propagate, "message")  => forwarded(values)
        case _                                    => None
      }
    })

  private def items(message: AclMessage): Option[(String, Seq[Expression])] =
    Expression.parse(message.content).toOption.collect {
      case Expression.Group(Expression.Atom(head) +: slots) =>
        head.toLowerCase -> slots
    }

  private def move(values: Slots): Option[Handoff] =
    for {
      name <- values.text(":name").filter(_.nonEmpty)
      identity <- values.text(":identity").filter(_.nonEmpty)
      kind <- values.text(":kind").flatMap(AgentKind.parse)
      needs <- NeedsText.read(values.get(":needs"))
      abi <- values.text(":abi")
      codeSize <- values.text(":code-size").flatMap(_.toLongOption)
      dataSize <- values.text(":data-size").flatMap(_.toLongOption)
    } yield Handoff.Move(
      LocalName(name),
      Identity(identity),
      kind,
      needs,
      abi,
      codeSize,
      dataSize
    )

  private def create(values: Slots): Option[Handoff] = {
    val code = values.text(":code").map(Slots.decode)
    values
      .bytes(":data")
      // 書かれているのに読めないモジュールは、書かれていないことにしません
      .filter(_ => code.forall(_.nonEmpty))
      .map(Handoff.Create(_, code.flatten))
  }

  private def forwarded(values: Slots): Option[Handoff] =
    values
      .bytes(":acl")
      .flatMap(_.decodeUtf8.toOption)
      .flatMap(AclCodec.decode(_).toOption)
      .map(Handoff.Forwarded.apply)
}
