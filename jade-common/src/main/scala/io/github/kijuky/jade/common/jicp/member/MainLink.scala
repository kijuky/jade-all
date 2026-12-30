// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.member

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.ManagerAddress
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.NodeService
import io.github.kijuky.jade.common.jicp.protocol.PlatformCommand
import io.github.kijuky.jade.common.jicp.protocol.Reply
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.protocol.Verb
import io.github.kijuky.jade.common.jicp.registry.Services
import io.github.kijuky.jade.common.model.NodeId
import io.github.kijuky.jade.common.model.TransportAddress

import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** 参加しているメインコンテナーとのやりとりです。メインコンテナーが代わると、接続先が変わります。 */
private[jade] final class MainLink(
    transport: JicpLink,
    joinedTo: Endpoint
)(using ExecutionContext) {
  private val main = AtomicReference(joinedTo)

  /** `jicp://ホスト:ポート` の形のアドレスに、接続先を変えます。 */
  def moveTo(address: TransportAddress): Unit = {
    main.set(ManagerAddress.read(address))
  }

  def platformCall(code: PlatformCommand, params: Value*): Future[Value] =
    MainLink.platformCall(transport, main.get())(code, params*)

  /** メインコンテナーのサービスを呼びます。 */
  def call(verb: Verb, params: Value*): Future[Value] =
    slice(verb.service, Services.MainSlice).flatMap(target => {
      val command = Services.horizontal(target.id, verb, params*)
      transport
        .call(address(target), command)
        .map(response => {
          MainLink.result(response) match {
            case Value.Serialized(_) =>
              sys.error(s"the main container refused $verb")
            case other => other
          }
        })
    })

  def slice(service: NodeService, sliceName: String): Future[NodeRef] =
    platformCall(
      PlatformCommand.FindSlice,
      Value.Text(service.wire),
      Value.Text(sliceName)
    ).map {
      case Value.Slice(_, found) => found
      case other => sys.error(s"no $service slice in $sliceName: $other")
    }

  def address(target: NodeRef): Endpoint =
    target.addresses.headOption.getOrElse(main.get())

  // jade-on-pekko だけが持つ問い合わせです。JADE-S のメインコンテナーは、知らないと答えます
  def unlessJadeS[A](call: Future[A])(otherwise: => A): Future[A] =
    call.recover({
      case error
          if error.getMessage.contains(
            s"Service ${NodeService.Security.wire} Unknown"
          ) =>
        otherwise
    })
}

private[jade] object MainLink {

  def platformCall(transport: JicpLink, main: Endpoint)(
      command: PlatformCommand,
      params: Value*
  )(using ExecutionContext): Future[Value] =
    transport.call(main, Command(command.code, NodeId.Platform, params)).map(
      result
    )

  private def result(response: Command): Value = {
    require(response.code == Reply.Ok.code, s"error: ${response.params}")
    response.params.headOption.getOrElse(Value.Null)
  }
}
