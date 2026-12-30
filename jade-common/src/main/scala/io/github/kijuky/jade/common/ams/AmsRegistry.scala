package io.github.kijuky.jade.common.ams

import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.acl.ManagementContent
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress

/** AMS（ホワイトページ）のレジストリが、1 通の依頼にどう答えるかです。動いているエージェントを集めることと、状態を変えることは、実行環境ごとに書きます。
  *
  * レジストリは、動いているエージェントに、依頼で変えた分を重ねたものです。
  *
  * @param mayDescribe 送信者が、名前の記述を変えてよいかです。引数は送信者、操作、名前です
  */
private[jade] final class AmsRegistry(
    platform: PlatformName,
    address: TransportAddress,
    mayDescribe: (Option[AgentId], String, LocalName) => Boolean
) {

  /** 依頼に答え、変えた分を返します。
    *
    * @param names 動いているエージェントのローカル名
    */
  def answer(
      changes: AmsRegistry.Changes,
      names: Seq[String],
      message: AclMessage
  ): (AmsRegistry.Changes, AclMessage) =
    answer(changes, current(names, changes), message)

  /** 拒否したときの返事です。 */
  def unauthorised(message: AclMessage): AclMessage = {
    val action = ManagementContent.read(message.content).map(_.action)
    action.fold(
      message.reply(Performative.NotUnderstood, _),
      found => {
        val error = ManagementContent.error(found, "unauthorised")
        message.reply(Performative.Failure, error)
      }
    )
  }

  /** `modify` で状態を変える依頼なら、名前と、止めるかどうかです。 */
  def stateChange(message: AclMessage): Option[(AgentId, Boolean)] =
    ManagementContent
      .read(message.content)
      .toOption
      .filter(_.operation == "modify")
      .flatMap(_.arguments.headOption.map(AmsCodec.read))
      .flatMap(wanted => {
        val suspended =
          Map("suspended" -> true, "active" -> false).get(wanted.state)
        wanted.name.zip(suspended)
      })

  // JADE と同じく、指定が無ければ 1 件、負の値は「全部」ですが 100 件までです
  private def limit(request: ManagementContent.Request): Int =
    request.arguments
      .lift(1)
      .flatMap(ManagementContent.fields(_).get(":max-results"))
      .flatMap(_.text.toIntOption)
      .fold(1)(requested => if (requested < 0) 100 else requested)

  private def current(
      names: Seq[String],
      changes: AmsRegistry.Changes
  ): Map[String, AmsDescription] = {
    val alive =
      names.map(name => {
        val id = AgentId(s"$name@$platform", Seq(address))
        AgentName.key(id.name) -> AmsDescription(Some(id), "active", "")
      })
    changes.foldLeft(alive.toMap)({ case (entries, (key, change)) =>
      change.fold(entries.removed(key))(entries.updated(key, _))
    })
  }

  private def answer(
      changes: AmsRegistry.Changes,
      entries: Map[String, AmsDescription],
      message: AclMessage
  ): (AmsRegistry.Changes, AclMessage) =
    ManagementContent
      .read(message.content)
      .fold(
        problem => {
          (changes, message.reply(Performative.NotUnderstood, problem))
        },
        perform(changes, entries, message, _)
      )

  private def perform(
      changes: AmsRegistry.Changes,
      entries: Map[String, AmsDescription],
      message: AclMessage,
      request: ManagementContent.Request
  ): (AmsRegistry.Changes, AclMessage) = {
    val wanted =
      request.arguments.headOption.fold(AmsDescription(None, "", ""))(
        AmsCodec.read
      )
    val key = AgentName.key(wanted.name.fold("")(_.name))
    def inform(content: String) =
      message.reply(Performative.Inform, content)
    def change(allowed: Boolean, reason: String, to: Option[AmsDescription]) =
      if (allowed) {
        val done = inform(ManagementContent.done(request.action))
        (changes.updated(key, to), done)
      } else {
        val error = ManagementContent.error(request.action, reason)
        (changes, message.reply(Performative.Failure, error))
      }
    def found(items: Seq[Expression]) =
      (changes, inform(ManagementContent.result(request.action, items)))
    val known = entries.contains(key)
    val describing =
      Set("register", "modify", "deregister").contains(request.operation)
    val permitted =
      !describing || mayDescribe(
        message.sender,
        request.operation,
        wanted.name.fold(LocalName(""))(_.localName)
      )
    request.operation match {
      case _ if !permitted => (changes, unauthorised(message))
      case "register"      => change(!known, "already-registered", Some(wanted))
      case "modify"        => change(known, "not-registered", Some(wanted))
      case "deregister"    => change(known, "not-registered", None)
      case "search"        =>
        val matched = entries.values.filter(_.matches(wanted)).toSeq
        found(matched.take(limit(request)).map(AmsCodec.write))
      case "get-description" => found(Seq(AmsCodec.platform(platform, address)))
      case other => (changes, message.reply(Performative.NotUnderstood, other))
    }
  }
}

private[jade] object AmsRegistry {

  /** 依頼で変えた分です。None は、レジストリから外したことを表します。 */
  type Changes = Map[String, Option[AmsDescription]]
}
