package io.github.kijuky.jade.common.df

import io.github.kijuky.jade.common.acl.ManagementContent
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.Performative

/** DF が依頼を拒否する返事です。 */
private[jade] object DfReplies {

  def failure(
      message: AclMessage,
      request: DfCodec.Request,
      reason: String
  ): AclMessage =
    message.reply(
      Performative.Failure,
      ManagementContent.error(request.action, reason)
    )

  def notUnderstood(message: AclMessage, problem: String): AclMessage =
    message.reply(Performative.NotUnderstood, problem)
}
