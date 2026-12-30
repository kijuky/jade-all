package io.github.kijuky.jade.pekko.mtp

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import org.apache.pekko.actor.typed.ActorSystem
import org.apache.pekko.stream.Materializer

import java.time.Clock

/** MTP に渡す、プラットフォームの側のものです。
  *
  * @param inbound 届いたメッセージと、その宛先を渡します
  * @param warn 受け付けられなかった理由を渡します
  * @param materializer stream はこれで起動します。プラットフォームを閉じると止まります
  */
final case class MtpContext(
    inbound: (AclMessage, Seq[AgentId]) => Unit,
    warn: String => Unit,
    system: ActorSystem[?],
    materializer: Materializer,
    clock: Clock
)
