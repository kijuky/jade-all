package io.github.kijuky.jade.common.df

import io.github.kijuky.jade.common.acl.AgentIdentifier
import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.acl.FipaDate
import io.github.kijuky.jade.common.acl.ManagementContent

/** `df-agent-description` の読み書きです。 */
private[jade] object DescriptionCodec {

  def write(description: AgentDescription): Expression = {
    val values =
      Seq(
        description.agent.map(":name" -> AgentIdentifier.write(_)),
        set(":services", description.services.map(write)),
        texts(":protocols", description.protocols),
        texts(":languages", description.languages),
        texts(":ontologies", description.ontologies),
        description.leaseTime.map(at => {
          ":lease-time" -> Expression.Verbatim(FipaDate.write(at))
        })
      ).flatten
    Expression.list("df-agent-description", Expression.slots(values))
  }

  def read(description: Expression): AgentDescription = {
    val slots = ManagementContent.fields(description)
    AgentDescription(
      slots.get(":name").flatMap(AgentIdentifier.read),
      items(slots, ":services").map(readService),
      items(slots, ":protocols").map(_.text),
      items(slots, ":languages").map(_.text),
      items(slots, ":ontologies").map(_.text),
      slots.get(":lease-time").flatMap(at => FipaDate.read(at.text))
    )
  }

  private def write(service: Service): Expression = {
    val names =
      Seq(
        ":name" -> service.name,
        ":type" -> service.serviceType,
        ":ownership" -> service.ownership
      ).collect {
        case (key, value) if value.nonEmpty => key -> Expression.Atom(value)
      }
    val sets =
      Seq(
        texts(":protocols", service.protocols),
        texts(":languages", service.languages),
        texts(":ontologies", service.ontologies),
        set(":properties", service.properties.map(write))
      ).flatten
    Expression.list("service-description", Expression.slots(names ++ sets))
  }

  private def write(property: Property): Expression = {
    val value =
      property.value match {
        case text: String => Expression.Atom(text)
        case number       => Expression.Verbatim(number.toString)
      }
    val values =
      Map(":name" -> Expression.Atom(property.name), ":value" -> value)
    Expression.list("property", Expression.slots(values))
  }

  private def readService(service: Expression): Service = {
    val slots = ManagementContent.fields(service)
    def text(key: String) = slots.get(key).fold("")(_.text)
    Service(
      text(":type"),
      text(":name"),
      text(":ownership"),
      items(slots, ":protocols").map(_.text),
      items(slots, ":languages").map(_.text),
      items(slots, ":ontologies").map(_.text),
      items(slots, ":properties").map(readProperty)
    )
  }

  private def readProperty(property: Expression): Property = {
    val slots = ManagementContent.fields(property)
    val value = slots.get(":value").fold("")(readValue)
    Property(slots.get(":name").fold("")(_.text), value)
  }

  // 引用符の無い数は、数として持ちます。書き戻したときに型が変わらないようにするためです
  private def readValue(value: Expression): String | Long | Double =
    value match {
      case Expression.Atom(raw) if "-+0123456789".contains(raw.head) =>
        raw.toLongOption.orElse(raw.toDoubleOption).getOrElse(raw)
      case other => other.text
    }

  private def set(
      key: String,
      values: Seq[Expression]
  ): Option[(String, Expression)] =
    Option.when(values.nonEmpty)(key -> Expression.list("set", values))

  private def texts(
      key: String,
      values: Seq[String]
  ): Option[(String, Expression)] =
    set(key, values.map(Expression.Atom.apply))

  private def items(
      slots: Map[String, Expression],
      key: String
  ): Seq[Expression] =
    slots.get(key) match {
      case Some(Expression.Group(_ +: found)) => found
      case _                                  => Nil
    }
}
