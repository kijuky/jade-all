// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.codec

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.jicp.codec.Wire
import io.github.kijuky.jade.common.jicp.protocol.ContainerId
import io.github.kijuky.jade.common.jicp.protocol.MtpDescriptor
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.NodeId
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.Credentials
import io.github.kijuky.jade.common.security.serialization.SecurityObjects
import scodec.Codec
import scodec.bits.ByteVector
import scodec.codecs

import java.nio.charset.StandardCharsets

/** コンテナーのノードを表す値の形です。 */
private[jade] object NodeCodecs {

  private val host: Codec[Host] = Wire.utf.xmap(Host(_), _.value)

  private val containerName: Codec[ContainerName] =
    Wire.utf.xmap(ContainerName(_), identity)

  private val className: Codec[ClassName] =
    Wire.utf.xmap(ClassName(_), identity)

  val container: Codec[ContainerId] = (containerName :: host).as[ContainerId]

  // プロトコル、ホスト、ポート、file、anchor の順です
  val address: Codec[Endpoint] =
    (Wire.string :: Wire.string :: Wire.string :: Wire.optionalString :: Wire.optionalString).xmap(
      (_, host, port, _, _) => Endpoint(Host(host), Port(port.toInt)),
      address =>
        ("jicp", address.host.value, address.port.number.toString, "", "")
    )

  /** ノードの中のアドレスは、値の形で並びます。 */
  def node(value: Codec[Value]): Codec[NodeRef] = {
    // 2 つ目は、このノードがプラットフォーム管理を兼ねるかどうかです。兼ねないと名乗ります
    val layout =
      Wire.string :: Wire.absent :: Wire.utf :: codecs.int32 :: Wire.string :: codecs.listOfN(
        codecs.int32,
        value
      )
    layout.xmap(
      (name, _, _, id, platform, values) => {
        val addresses =
          values.collect { case Value.Address(address) => address }
        NodeRef(
          ContainerName(name),
          NodeId(id),
          PlatformName(platform),
          addresses
        )
      },
      node => {
        (
          node.name,
          (),
          "jade.imtp.leap.NodeStub",
          node.id,
          node.platform,
          node.addresses.map(Value.Address.apply).toList
        )
      }
    )
  }

  /** ノード、コンテナー、親ノード、ユーザー名、認証などの 4 つの値の順です。後ろは使いません。 */
  def description(value: Codec[Value]): Codec[Value.NodeDescription] = {
    val parent =
      Wire.flag.consume(codecs.conditional(_, node(value)))(_.isDefined)
    val layout =
      node(value) ::
        conditionalContainer ::
        parent ::
        Wire.optionalString ::
        codecs.listOfN(codecs.provide(4), value)
    // ユーザー名と、4 つの値の先頭のパスワードは、JADE-S と同じ形です
    layout.xmap(
      (ref, id, _, user, values) => {
        val password =
          values.collectFirst({ case Value.Bytes(bytes) =>
            String(bytes.toArray, StandardCharsets.UTF_8)
          })
        Value.NodeDescription(
          ref,
          id.getOrElse(ContainerId(ref.name, Host(""))),
          password.filter(_ => user.nonEmpty).map(
            Credentials(UserName(user), _)
          )
        )
      },
      description => {
        val password =
          description.owner.fold(Value.Null)(owner => {
            Value.Bytes(
              ByteVector(owner.password.getBytes(StandardCharsets.UTF_8))
            )
          })
        // JADE-S のメインコンテナーは、3 つ目の所有者の principal で、参加の権限を確かめます
        val principal =
          description.owner.fold(Value.Null)(owner => {
            Value.Serialized(ByteVector(SecurityObjects.principal(owner.user)))
          })
        val values = List(password, Value.Null, principal, Value.Null)
        val user = description.owner.fold("")(_.user)
        (description.node, Some(description.container), None, user, values)
      }
    )
  }

  // 有無の後に、件数と文字列が並びます
  private val strings: Codec[Seq[String]] =
    Wire.flag
      .consume(
        codecs.conditional(_, codecs.listOfN(codecs.int32, Wire.string))
      )(_.isDefined)
      .xmap(
        _.fold(Nil: Seq[String])(identity),
        found => Some(found.toList)
      )

  private val addresses: Codec[Seq[TransportAddress]] =
    strings.xmap(_.map(TransportAddress.apply), identity)

  val mtp: Codec[MtpDescriptor] =
    (Wire.utf :: className :: addresses :: strings).as[MtpDescriptor]

  private val conditionalContainer: Codec[Option[ContainerId]] =
    Wire.flag.consume(codecs.conditional(_, container))(_.isDefined)
}
