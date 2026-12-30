// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.pekko.jicp.frontend

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.jicp.frontend.BackEnd
import io.github.kijuky.jade.common.jicp.frontend.FrontCommand
import io.github.kijuky.jade.common.jicp.frontend.FrontEndReplies
import io.github.kijuky.jade.common.jicp.frontend.FrontEndSessions
import io.github.kijuky.jade.pekko.Listening
import io.github.kijuky.jade.pekko.assembly.Scope
import org.apache.pekko.actor.typed.ActorSystem
import org.apache.pekko.stream.Materializer
import org.apache.pekko.stream.scaladsl.Sink
import org.apache.pekko.stream.scaladsl.Tcp

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** JADE の分割コンテナーの FrontEnd（`jade.MicroBoot` など）の接続を受け付けます。 */
private[pekko] final class FrontEndServer private (
    val port: Port,
    binding: Tcp.ServerBinding,
    sessions: FrontEndSessions
) extends AutoCloseable {

  override def close(): Unit = {
    sessions.endAll()
    binding.unbind()
    ()
  }
}

private[pekko] object FrontEndServer {

  /** @param create
    *   依頼の内容から BackEnd を作ります。渡す関数で、FrontEnd にコマンドを送ります
    */
  def bind(at: Endpoint, security: Security)(
      create: (
          Map[String, String],
          FrontCommand => Unit
      ) => Future[BackEnd]
  )(using scope: Scope): Future[FrontEndServer] = {
    given system: ActorSystem[?] = scope.system
    given ExecutionContext = system.executionContext
    given Materializer = scope.materializer
    val sessions = FrontEndSessions(at.host, create)(using scope.engine)
    val flows =
      FrontEndFlows(FrontEndReplies(at.host, sessions)(using scope.engine))
    Listening
      .on(security, at)(using system)
      .to(Sink.foreach(incoming => {
        incoming.handleWith(flows.flow)
        ()
      }))
      .run()
      .map(binding => {
        FrontEndServer(Port(binding.localAddress.getPort), binding, sessions)
      })
  }
}
