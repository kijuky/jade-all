package io.github.kijuky.jade.common.ams.observation

import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress

import scala.collection.immutable.VectorMap

/** イベントを重ねた、プラットフォームの今の姿です。通知は、JADE-Introspection の event-record で返します。
  *
  * @param platform プラットフォームの名前
  * @param host コンテナーのアドレスとして通知する値
  * @param agents エージェントの名前の鍵から、その状態を引きます
  * @param mtps MTP のアドレスと、それを持つコンテナーの名前の組です
  */
private[jade] final case class PlatformView(
    platform: PlatformName,
    host: Host,
    containers: Seq[ContainerName],
    agents: VectorMap[String, PlatformView.Entry],
    mtps: Seq[(TransportAddress, ContainerName)]
) {
  private def news: IntrospectionNews =
    IntrospectionNews(platform, host)

  /** 購読を始めた相手に送る、今の姿です。 */
  def snapshot(description: Expression): Seq[Expression] = {
    val added =
      containers.flatMap(name => {
        val routes =
          mtps.collect({
            case (address, container) if container == name =>
              news.mtp("added-mtp", address, container)
          })
        news.container("added-container", name) +: routes
      })
    news.reset +: added :++
      agents.values.map(news.born) :+
      news.platform(description)
  }

  /** イベントを反映した姿と、購読している相手への通知を返します。 */
  def apply(event: PlatformEvent): (PlatformView, Seq[Expression]) =
    event match {
      case PlatformEvent.ContainerAdded(name) =>
        val next = copy(containers = containers :+ name)
        (next, Seq(news.container("added-container", name)))
      case PlatformEvent.ContainerRemoved(name)       => removeContainer(name)
      case PlatformEvent.MtpAdded(address, container) =>
        val next = copy(mtps = mtps :+ (address -> container))
        (next, Seq(news.mtp("added-mtp", address, container)))
      case PlatformEvent.MtpRemoved(address, container) =>
        val next = copy(mtps = mtps.filterNot(_ == (address -> container)))
        (next, Seq(news.mtp("removed-mtp", address, container)))
      case PlatformEvent.AgentBorn(localName, container) =>
        val entry = PlatformView.Entry(localName, container, false)
        val next =
          copy(agents = agents.updated(AgentName.key(localName), entry))
        (next, Seq(news.born(entry)))
      case PlatformEvent.AgentDead(localName) =>
        change(localName, "dead-agent", _ => None)
      case PlatformEvent.AgentMoved(localName, to) => moved(localName, to)
      case PlatformEvent.AgentSuspended(localName) =>
        change(
          localName,
          "suspended-agent",
          entry => Some(entry.copy(suspended = true))
        )
      case PlatformEvent.AgentResumed(localName) =>
        change(
          localName,
          "resumed-agent",
          entry => Some(entry.copy(suspended = false))
        )
      // 通信は、姿を変えません
      case PlatformEvent.MessageSent(_) | PlatformEvent.MessagePosted(_, _) |
          PlatformEvent.MessageReceived(_, _) =>
        (this, Nil)
    }

  // そこに居たエージェントは、コンテナーより先に居なくなります
  private def removeContainer(
      name: ContainerName
  ): (PlatformView, Seq[Expression]) = {
    val gone = agents.values.filter(_.container == name).map(_.name).toSeq
    val (emptied, dead) =
      gone.foldLeft[(PlatformView, Seq[Expression])]((this, Nil))({
        case ((view, sent), localName) =>
          val (next, news) = view.apply(PlatformEvent.AgentDead(localName))
          (next, sent ++ news)
      })
    val next =
      emptied.copy(
        containers = emptied.containers.filterNot(_ == name),
        mtps = emptied.mtps.filterNot({ case (_, found) => found == name })
      )
    (next, dead :+ news.container("removed-container", name))
  }

  // 居ないエージェントは、何も変えません
  private def ifPresent(key: String)(
      update: PlatformView.Entry => (PlatformView, Seq[Expression])
  ): (PlatformView, Seq[Expression]) =
    agents.get(key).fold[(PlatformView, Seq[Expression])]((this, Nil))(update)

  private def moved(
      localName: LocalName,
      to: ContainerName
  ): (PlatformView, Seq[Expression]) = {
    val key = AgentName.key(localName)
    ifPresent(key)(entry => {
      val next = agents.updated(key, entry.copy(container = to))
      (copy(agents = next), Seq(news.moved(entry, to)))
    })
  }

  private def change(
      localName: LocalName,
      event: String,
      to: PlatformView.Entry => Option[PlatformView.Entry]
  ): (PlatformView, Seq[Expression]) = {
    val key = AgentName.key(localName)
    ifPresent(key)(entry => {
      val next = to(entry).fold(agents.removed(key))(agents.updated(key, _))
      (copy(agents = next), Seq(news.changed(event, entry)))
    })
  }
}

private[jade] object PlatformView {
  final case class Entry(
      name: LocalName,
      container: ContainerName,
      suspended: Boolean
  )
}
