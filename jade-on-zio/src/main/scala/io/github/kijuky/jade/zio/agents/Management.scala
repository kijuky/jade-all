package io.github.kijuky.jade.zio.agents

import io.github.kijuky.jade.common.ams.AmsCodec
import io.github.kijuky.jade.common.ams.AmsRegistry
import io.github.kijuky.jade.common.ams.JadeManagement
import io.github.kijuky.jade.common.ams.observation.Introspection
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.zio.AgentContext
import io.github.kijuky.jade.zio.ZioAgent
import zio.UIO
import zio.ZIO

/** `ams` という名前で動かす、AMS（ホワイトページ）のエージェントです。答え方は jade-on-pekko と共有します。
  *
  * JADE の管理の操作（JADE-Agent-Management）は、[[JadeManagement]] が、ほかのコンテナーも含めて答えます。
  *
  * @param living 動いているエージェントのローカル名です
  */
private[zio] final class Management(
    platform: PlatformName,
    address: TransportAddress,
    living: UIO[Seq[String]],
    management: JadeManagement
) {
  private val registry =
    AmsRegistry(platform, address, management.permissions.mayDescribe)

  val agent: ZioAgent =
    ZioAgent(context => {
      ZIO.iterate(Map.empty: AmsRegistry.Changes)(_ => true)(changes => {
        context.receive.flatMap(answer(context, changes, _))
      })
    })

  // 管理の操作は、ほかのコンテナーの返事を待つので、レジストリの依頼を止めないように、別のファイバーで答えます
  private def answer(
      context: AgentContext,
      changes: AmsRegistry.Changes,
      message: AclMessage
  ) =
    message.ontology match {
      case "JADE-Agent-Management" | "jade-mobility-ontology" =>
        ZIO
          .fromFuture(_ => management.answer(message))
          .flatMap(context.send)
          .ignore
          .forkScoped
          .as(changes)
      case Introspection.Ontology =>
        val notice =
          message.reply(Performative.Inform).copy(sender = Some(context.id))
        ZIO
          .foreachDiscard(
            management.watch(
              message,
              notice,
              AmsCodec.platform(platform, address)
            )
          )(context.send)
          .as(changes)
      case _ => described(context, changes, message)
    }

  // 状態の変更は、実際のエージェントに反映してから答えます
  private def described(
      context: AgentContext,
      changes: AmsRegistry.Changes,
      message: AclMessage
  ): UIO[AmsRegistry.Changes] =
    ZIO
      .fromFuture(_ => management.changeState(registry, message))
      .orElseSucceed(false)
      .flatMap(allowed => {
        if (!allowed) context.send(registry.unauthorised(message)).as(changes)
        else
          living.flatMap(names => {
            val (next, reply) = registry.answer(changes, names, message)
            context.send(reply).as(next)
          })
      })
}
