// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.registry

import io.github.kijuky.jade.common.jicp.protocol.MtpDescriptor
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName

/** メインコンテナーが持つ、コンテナーとエージェントのロケーションの一覧です。
  *
  * @param containers コンテナーの名前から、そのノードを引きます
  * @param locations エージェントのローカル名から、居るコンテナーの名前を引きます
  * @param added これまでに追加したコンテナーの数です。名前の番号に使います
  */
private[jade] final case class Registry(
    containers: Map[ContainerName, NodeRef],
    locations: Map[String, Registry.Location],
    added: Int,
    routes: Seq[(MtpDescriptor, ContainerName)],
    topical: Set[ContainerName]
) {

  def addRoute(descriptor: MtpDescriptor, container: ContainerName): Registry =
    copy(routes = routes :+ (descriptor -> container))

  def removeRoute(
      descriptor: MtpDescriptor,
      container: ContainerName
  ): Registry =
    copy(routes = routes.filterNot(_ == (descriptor -> container)))

  /** トピックの登録を受けるコンテナーです。 */
  def subscribers: Seq[NodeRef] =
    topical.toSeq.flatMap(containers.lift)

  /** コンテナーに居るエージェントのローカル名です。 */
  def residents(container: ContainerName): Seq[LocalName] =
    locations.values.filter(_.container == container).map(_.agent).toSeq

  /** コンテナーに名前を付けて追加します。
    *
    * JADE と同じく、相手が名前を持っていて、使われていなければ、その名前にします。参加し直すコンテナーは名前が変わりません。
    */
  def add(node: NodeRef): (Registry, ContainerName) = {
    val wanted =
      Option(node.name).filter(name => {
        name != NodeRef.Unnamed && !containers.contains(ContainerName(name))
      })
    val (number, name) =
      wanted.fold({
        val found =
          Iterator
            .from(added + 1)
            .filterNot(n => containers.contains(ContainerName(s"Container-$n")))
            .next()
        (found, s"Container-$found")
      })((added, _))
    val next =
      containers.updated(
        ContainerName(name),
        node.copy(name = ContainerName(name))
      )
    (copy(containers = next, added = number), ContainerName(name))
  }

  /** コンテナーと、そこに居たエージェントを外します。 */
  def remove(name: ContainerName): Registry =
    copy(
      containers = containers.removed(name),
      topical = topical.excl(name),
      locations = locations.filter((_, found) => found.container != name),
      routes = routes.filterNot({ case (_, container) => container == name })
    )

  /** エージェントのロケーションを足します。名前は全体で一意なので、同じ名前があれば `None` です。 */
  def claim(agent: LocalName, container: ContainerName): Option[Registry] = {
    val key = AgentName.key(agent)
    Option.unless(locations.contains(key))(
      copy(locations =
        locations.updated(key, Registry.Location(agent, container))
      )
    )
  }

  /** 知っているエージェントなら、居るコンテナーを変えます。 */
  def move(agent: LocalName, container: ContainerName): Option[Registry] = {
    val key = AgentName.key(agent)
    locations
      .get(key)
      .map(found => {
        val next = found.copy(container = container)
        copy(locations = locations.updated(key, next))
      })
  }

  def forget(agent: LocalName): Registry =
    copy(locations = locations.removed(AgentName.key(agent)))

  /** エージェントが居るコンテナーの名前です。 */
  def location(agent: LocalName): Option[ContainerName] =
    locations.get(AgentName.key(agent)).map(_.container)

  /** ロケーションの分かっている、すべてのエージェントのローカル名です。 */
  def agentNames: Seq[LocalName] =
    locations.values.map(_.agent).toSeq

  /** エージェントが居る、ほかのコンテナーのノードです。 */
  def nodeOf(agent: LocalName): Option[NodeRef] =
    location(agent).flatMap(containers.lift)
}

private[jade] object Registry {

  def apply(): Registry =
    Registry(Map.empty, Map.empty, 0, Nil, Set.empty)

  /** エージェントの、起動したときの名前と、居るコンテナーの名前です。 */
  final case class Location(agent: LocalName, container: ContainerName)
}
