package io.github.kijuky.jade.iiop.common

import io.github.kijuky.jade.common.acl.AclCodec
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.iiop.common.wire.FIPA.FipaMessage
import io.github.kijuky.jade.iiop.common.wire.FIPA._MTSImplBase

/** IIOP でメッセージを受け取るエンドポイントです。 */
private[common] final class FipaServant(
    marshalling: Marshalling,
    inbound: (AclMessage, Seq[AgentId]) => Unit,
    warn: String => Unit
) extends _MTSImplBase {

  override def message(sent: FipaMessage): Unit = {
    val charset = marshalling.encoding(sent)
    AclCodec
      .decode(String(sent.messageBody, charset), charset)
      .fold(
        problem => warn(s"rejected a message: $problem"),
        inbound(_, marshalling.receivers(sent))
      )
  }
}
