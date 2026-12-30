package io.github.kijuky.jade.common.ams

import io.github.kijuky.jade.common.acl.AgentIdentifier
import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.acl.ManagementContent
import io.github.kijuky.jade.common.jicp.protocol.ContainerId
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress

/** AMS のレジストリの 1 件（ams-agent-description）です。空の文字列は、指定が無いことを表します。 */
private[jade] final case class AmsDescription(
    name: Option[AgentId],
    state: String,
    ownership: String
) {

  /** 条件の項目をすべて満たすかどうかです。 */
  def matches(template: AmsDescription): Boolean =
    template.name.forall(wanted => {
      name.exists(_.name.equalsIgnoreCase(wanted.name))
    }) &&
      (template.state.isEmpty || template.state == state) &&
      (template.ownership.isEmpty || template.ownership == ownership)
}

private[jade] object AmsCodec {

  def read(expression: Expression): AmsDescription = {
    val slots = ManagementContent.fields(expression)
    AmsDescription(
      slots.get(":name").flatMap(AgentIdentifier.read),
      slots.get(":state").fold("")(_.text),
      slots.get(":ownership").fold("")(_.text)
    )
  }

  def write(description: AmsDescription): Expression = {
    val name = description.name.map(":name" -> AgentIdentifier.write(_))
    val texts =
      Seq(
        ":state" -> description.state,
        ":ownership" -> description.ownership
      ).collect {
        case (key, value) if value.nonEmpty => key -> Expression.Atom(value)
      }
    Expression.list(
      "ams-agent-description",
      Expression.slots(name.toSeq ++ texts)
    )
  }

  /** プラットフォームの説明（ap-description）です。`address` は HTTP の MTP の URL です。 */
  def platform(name: String, address: TransportAddress): Expression = {
    val values =
      Map(
        ":name" -> Expression.Atom("http"),
        ":type" -> Expression.Atom("fipa.mts.mtp.http.std"),
        ":addresses" -> Expression.list(
          "sequence",
          Seq(Expression.Atom(address))
        )
      )
    val service = Expression.list("ap-service", Expression.slots(values))
    Expression.list(
      "ap-description",
      Expression.slots(
        Map(
          ":name" -> Expression.Atom(name),
          ":ap-services" -> Expression.list("set", Seq(service))
        )
      )
    )
  }

  /** JADE の `container-ID` の表現です。 */
  def container(id: ContainerId): Expression =
    Expression.list(
      "container-ID",
      Expression.slots(
        Map(
          ":name" -> Expression.Atom(id.name),
          ":address" -> Expression.Atom(id.address.value)
        )
      )
    )
}
