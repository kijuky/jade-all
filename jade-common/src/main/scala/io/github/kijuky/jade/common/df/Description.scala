package io.github.kijuky.jade.common.df

import io.github.kijuky.jade.common.model.AgentId

import java.time.Instant

/** サービスの性質です。 */
final case class Property(name: String, value: String | Long | Double) {

  /** 名前が同じで、値が同じかどうかです。JADE と同じく、文字列の値は大文字と小文字を区別しません。 */
  def matches(wanted: Property): Boolean =
    name == wanted.name && {
      (value, wanted.value) match {
        case (mine: String, theirs: String) => mine.equalsIgnoreCase(theirs)
        case (mine, theirs)                 => mine == theirs
      }
    }
}

/** DF に登録するサービスです。空文字列と空の並びは、指定が無いことを表します。 */
final case class Service(
    serviceType: String,
    name: String,
    ownership: String,
    protocols: Seq[String],
    languages: Seq[String],
    ontologies: Seq[String],
    properties: Seq[Property]
) {

  /** 条件の項目をすべて満たすかどうかです。 */
  def matches(wanted: Service): Boolean =
    Matching.text(serviceType, wanted.serviceType) &&
      Matching.text(name, wanted.name) &&
      Matching.text(ownership, wanted.ownership) &&
      Matching.all(protocols, wanted.protocols) &&
      Matching.all(languages, wanted.languages) &&
      Matching.all(ontologies, wanted.ontologies) &&
      wanted.properties.forall(property => {
        properties.exists(_.matches(property))
      })
}

object Service {

  def apply(serviceType: String): Service =
    Service(serviceType, "")

  def apply(serviceType: String, name: String): Service =
    Service(serviceType, name, "", Nil, Nil, Nil, Nil)
}

/** DF に登録する、エージェントの説明です。検索の条件にも使います。
  *
  * @param leaseTime 登録の期限です。過ぎた登録は、検索で返しません
  */
final case class AgentDescription(
    agent: Option[AgentId],
    services: Seq[Service],
    protocols: Seq[String],
    languages: Seq[String],
    ontologies: Seq[String],
    leaseTime: Option[Instant]
) {

  /** 条件の項目をすべて満たすかどうかです。 */
  def matches(template: AgentDescription): Boolean =
    template.agent.forall(wanted => {
      agent.exists(mine => {
        mine.name.equalsIgnoreCase(wanted.name) &&
        Matching.all(mine.addresses, wanted.addresses)
      })
    }) &&
      Matching.all(protocols, template.protocols) &&
      Matching.all(languages, template.languages) &&
      Matching.all(ontologies, template.ontologies) &&
      template.services.forall(wanted => services.exists(_.matches(wanted)))

  private[jade] def isExpired(now: Instant): Boolean =
    leaseTime.exists(_.isBefore(now))
}

object AgentDescription {

  def apply(agent: Option[AgentId]): AgentDescription =
    AgentDescription(agent, Nil)

  def apply(
      agent: Option[AgentId],
      services: Seq[Service]
  ): AgentDescription =
    AgentDescription(agent, services, Nil, Nil, Nil, None)
}

// JADE の DF と同じ比べ方です
private object Matching {
  def text(mine: String, wanted: String): Boolean =
    wanted.isEmpty || mine.equalsIgnoreCase(wanted)

  def all(mine: Seq[String], wanted: Seq[String]): Boolean =
    wanted.forall(item => mine.exists(_.equalsIgnoreCase(item)))
}
