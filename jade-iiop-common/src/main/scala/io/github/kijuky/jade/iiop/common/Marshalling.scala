package io.github.kijuky.jade.iiop.common

import io.github.kijuky.jade.common.acl.AclCodec
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.iiop.common.wire.FIPA.AgentID
import io.github.kijuky.jade.iiop.common.wire.FIPA.DateTime
import io.github.kijuky.jade.iiop.common.wire.FIPA.Envelope
import io.github.kijuky.jade.iiop.common.wire.FIPA.FipaMessage
import io.github.kijuky.jade.iiop.common.wire.FIPA.Property
import org.omg.CORBA.Any as CorbaAny
import org.omg.CORBA.ORB
import org.omg.CORBA.TCKind

import java.nio.charset.Charset
import java.nio.charset.StandardCharsets
import java.time.Instant
import java.time.ZoneOffset

/** メッセージと、FIPA の IDL の型を行き来します。 */
private[common] final class Marshalling(orb: ORB) {

  def write(to: AgentId, message: AclMessage, at: Instant): FipaMessage = {
    val payload = AclCodec.encode(message).getBytes(StandardCharsets.UTF_8)
    // 使わない項目は、空で書きます
    val envelope =
      Envelope(
        Array(agent(to)),
        message.sender.toArray.map(agent),
        "",
        AclCodec.representation,
        payload.length,
        StandardCharsets.UTF_8.name,
        Array(dateTime(at)),
        Array.empty,
        Array(agent(to)),
        Array.empty,
        Array.empty,
        Array.empty
      )
    FipaMessage(Array(envelope), payload)
  }

  /** 宛先は intended-receiver を優先します。無ければ to です。エンベロープが複数あれば、後のものを使います。 */
  def receivers(message: FipaMessage): Seq[AgentId] = {
    def last(field: Envelope => Array[AgentID]) =
      message.messageEnvelopes.toSeq.map(field).findLast(_.nonEmpty)
    last(_.intendedReceiver)
      .orElse(last(_.to))
      .fold(Nil)(_.toSeq.map(read))
  }

  def encoding(message: FipaMessage): Charset =
    message.messageEnvelopes.toSeq
      .map(_.payloadEncoding)
      .findLast(_.nonEmpty)
      .fold(StandardCharsets.US_ASCII)(Charset.forName)

  private def agent(id: AgentId): AgentID =
    AgentID(
      id.name,
      id.addresses.toArray[String],
      id.resolvers.toArray.map(agent),
      id.userSlots.toArray.map((name, value) => Property(name, text(value)))
    )

  private def read(id: AgentID): AgentId =
    AgentId(
      id.name,
      id.addresses.toSeq.map(TransportAddress.apply),
      id.resolvers.toSeq.map(read),
      id.userDefinedProperties.toSeq
        .map(property => property.keyword -> show(property.value))
        .toMap
    )

  private def text(value: String): CorbaAny = {
    val any = orb.create_any()
    any.insert_string(value)
    any
  }

  // 値は、数と真偽値と文字列だけを読めます
  private def show(value: CorbaAny): String = {
    val kind = value.`type`().kind().value
    if (kind == TCKind._tk_string) value.extract_string()
    else if (kind == TCKind._tk_boolean) value.extract_boolean().toString
    else if (kind == TCKind._tk_long) value.extract_long().toString
    else if (kind == TCKind._tk_ulong) value.extract_ulong().toString
    else if (kind == TCKind._tk_short) value.extract_short().toString
    else if (kind == TCKind._tk_ushort) value.extract_ushort().toString
    else sys.error(s"unsupported property type: $kind")
  }

  private def dateTime(at: Instant): DateTime = {
    val time = at.atOffset(ZoneOffset.UTC)
    DateTime(
      time.getYear.toShort,
      time.getMonthValue.toShort,
      time.getDayOfMonth.toShort,
      time.getHour.toShort,
      time.getMinute.toShort,
      time.getSecond.toShort,
      (time.getNano / 1000000).toShort,
      'Z'
    )
  }
}
