package io.github.kijuky.jade.wasm.common

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.wasm.common.mobility.Handoff

/** モジュールの書いた相手を、権限に照らして、実際に送る相手にします。
  *
  * @param id モジュールを動かすエージェントです
  * @param located プラットフォームの場所として、ホストが知っているアドレスです
  */
private[wasm] final class Reach(
    val id: AgentId,
    val permissions: Seq[Permission],
    located: PlatformName => Seq[TransportAddress]
) {

  /** 送ってよければ、実際に送る形にします。 */
  def message(written: AclMessage): Option[AclMessage] =
    // 移動の会話を話すのは、ホストだけです
    if (Handoff.isPartOf(written)) None
    else
      for {
        receivers <- all(written.receivers)(agent("send", _))
        // 返事を代わりに送らせられないように、返信先も宛先と同じに確かめます
        replyTo <- all(written.replyTo)(answered)
      } yield written.copy(receivers = receivers, replyTo = replyTo)

  /** `capability` を使ってよい相手なら、実際の相手にします。 */
  def agent(capability: String, written: AgentId): Option[AgentId] = {
    // JADE は前後の空白を取り除くので、確かめる名前と送る名前をそろえます
    val name = written.name.trim
    val covering =
      permissions.filter(_.covers(Permission(capability, name)))
    Option.when(covering.nonEmpty)(
      if (covering.exists(_.isForAnyone)) written.copy(name = name)
      else AgentId(name, addresses(AgentId(name)))
    )
  }

  private def answered(written: AgentId): Option[AgentId] =
    if (written.name.trim.equalsIgnoreCase(id.name)) Some(id)
    else agent("send", written)

  // 相手を名前で絞っても、アドレスを選べれば、別の場所に送れてしまいます
  private def addresses(agent: AgentId): Seq[TransportAddress] =
    agent.platformName
      .filterNot(id.claims)
      .fold(Nil)(located)

  private def all(agents: Seq[AgentId])(
      check: AgentId => Option[AgentId]
  ): Option[Seq[AgentId]] = {
    val checked = agents.flatMap(check.apply)
    Option.when(checked.size == agents.size)(checked)
  }
}

private[wasm] object Reach {

  /** 名前とアドレスに、使えない文字が無いかどうかです。2.0.0 までの JADE は、エンベロープの XML に、置き換えずに書きます。 */
  def isReadable(agent: AgentId): Boolean =
    (agent.name.trim +: agent.addresses).forall(text => {
      !text.exists(c => c < ' ' || c == '<' || c == '>' || c == '&')
    })
}
