package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import zio.Queue
import zio.UIO
import zio.ZIO

/** トピックのテストで使うユーティリティです。 */
private[zio] trait ZioTopicTools extends ZioClusterTools {
  protected val jade: JadeNodes = JadeNodes(None)

  protected def publish(
      platform: ZioPlatform,
      to: AgentId,
      content: String
  ): UIO[Unit] =
    platform.send(
      AclMessage(Performative.Inform, Seq(to), content)
        .copy(sender = Some(platform.agentId(LocalName("publisher"))))
    )

  /** `platform` から送り、`got` に届いた `count` 件を、並べ替えて返します。 */
  protected def spread(got: Queue[String], count: Int)(
      platform: ZioPlatform,
      to: AgentId,
      content: String
  ): UIO[String] =
    publish(platform, to, content) *>
      ZIO.foreach(1 to count)(_ => got.take).map(_.sorted.mkString(" "))

  // JADE の listener は、受け取った内容を judge に通知します
  protected def judge(got: Queue[String]): ZioAgent =
    ZioAgent(context => {
      Behaviour.cyclic(
        context.receive.flatMap(message => got.offer(message.content))
      )
    })
}
