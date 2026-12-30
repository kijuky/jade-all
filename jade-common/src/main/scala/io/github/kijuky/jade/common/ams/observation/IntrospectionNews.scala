package io.github.kijuky.jade.common.ams.observation

import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.acl.AgentIdentifier
import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress

/** JADE-Introspection の event-record を組み立てます。 */
private[jade] final class IntrospectionNews(
    platformName: PlatformName,
    host: Host
) {

  /** 通知をここから積み直すという合図です。 */
  def reset: Expression =
    record(Expression.list("meta_reset-events", Nil))

  def platform(description: Expression): Expression =
    record(
      Expression.list(
        "platform-description",
        Expression.slots(Seq(":platform" -> description))
      )
    )

  def container(event: String, name: ContainerName): Expression =
    what(event, ":container" -> containerId(name))

  def mtp(
      event: String,
      address: TransportAddress,
      container: ContainerName
  ): Expression =
    what(
      event,
      ":address" -> Expression.Atom(address),
      ":where" -> containerId(container)
    )

  def born(entry: PlatformView.Entry): Expression = {
    val state = if (entry.suspended) "suspended" else "active"
    what(
      "born-agent",
      ":agent" -> identifier(entry.name),
      ":where" -> containerId(entry.container),
      ":state" -> Expression.Atom(state)
    )
  }

  def moved(entry: PlatformView.Entry, to: ContainerName): Expression =
    what(
      "moved-agent",
      ":agent" -> identifier(entry.name),
      ":from" -> containerId(entry.container),
      ":to" -> containerId(to)
    )

  /** 1 つのエージェントに起きたイベントです。 */
  def changed(event: String, entry: PlatformView.Entry): Expression =
    what(
      event,
      ":agent" -> identifier(entry.name),
      ":where" -> containerId(entry.container)
    )

  private def what(event: String, slots: (String, Expression)*): Expression =
    record(Expression.list(event, Expression.slots(slots)))

  private def record(found: Expression): Expression =
    Expression.list(
      "event-record",
      Expression.slots(Seq(":what" -> found))
    )

  private def identifier(localName: LocalName): Expression =
    AgentIdentifier.write(AgentId(s"$localName@$platformName"))

  private def containerId(name: ContainerName): Expression =
    Expression.list(
      "container-ID",
      Expression.slots(
        Seq(
          ":name" -> Expression.Atom(name),
          ":address" -> Expression.Atom(host.value)
        )
      )
    )
}
