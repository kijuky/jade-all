// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.main

import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.jicp.codec.MessageCodecs
import io.github.kijuky.jade.common.jicp.protocol.ContainerId
import io.github.kijuky.jade.common.jicp.protocol.MessagingRequest
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.registry.ContainerRegistry
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.model.ContainerName

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** メインコンテナーが受ける、配送と経路のコマンドです。 */
private[jade] final class MessagingRequests(
    local: LocalAgents,
    directory: PlatformDirectory,
    registry: ContainerRegistry,
    host: Host
)(using ExecutionContext) {

  def serve(request: MessagingRequest): Future[Value] =
    request match {
      case MessagingRequest.RouteOut(envelope, payload, receiver, address) =>
        MessageCodecs
          .message(envelope, payload)
          .toEither
          .fold(
            problem => local.warn(s"cannot read a message: $problem"),
            local.routeOut(_, receiver.copy(addresses = Seq(address)))
          )
        done
      case MessagingRequest.MtpInstalled(descriptor, container) =>
        directory.mtpInstalled(descriptor, container, Origin.Elsewhere)
        done
      case MessagingRequest.MtpRemoved(descriptor, container) =>
        directory.mtpRemoved(descriptor, container)
        done
      case MessagingRequest.Locate(id) =>
        registry
          .read(_.location(id.localName))
          .map(_.fold(Value.Null)(name => {
            Value.Container(ContainerId(ContainerName(name), host))
          }))
      case MessagingRequest.Notice => done
    }

  private def done: Future[Value] =
    Future.successful(Value.Null)
}
