package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.common.acl.AclCodec
import io.github.kijuky.jade.common.acl.AgentIdentifier
import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import jade.core.AID
import jade.lang.acl.ACLMessage
import jade.lang.acl.StringACLCodec

import java.nio.charset.StandardCharsets

/** JADE の型と、共通の型を行き来します。どちらも読み書きできる、FIPA の文字列表現を通します。 */
private[wasm] object AclConversion {
  private val charset = StandardCharsets.UTF_8

  def read(message: ACLMessage): Either[String, AclMessage] = {
    val written = StringACLCodec().encode(message, charset.name)
    AclCodec.decode(String(written, charset))
  }

  def write(message: AclMessage): ACLMessage = {
    val made =
      StringACLCodec()
        .decode(AclCodec.encode(message).getBytes(charset), charset.name)
    // 2.0.0 までの JADE はエンベロープに指定が無いと US-ASCII で送るので、UTF-8 を指定します
    made.setDefaultEnvelope()
    made.getEnvelope.setPayloadEncoding(charset.name)
    made
  }

  def read(id: AID): AgentId =
    Expression
      .parse(id.toString)
      .toOption
      .flatMap(AgentIdentifier.read)
      .getOrElse(AgentId(id.getName))
}
