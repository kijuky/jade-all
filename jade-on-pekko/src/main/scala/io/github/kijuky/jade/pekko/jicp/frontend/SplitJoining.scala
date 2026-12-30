// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.pekko.jicp.frontend

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.jicp.frontend.FrontCommand
import io.github.kijuky.jade.common.jicp.frontend.SplitContainer
import io.github.kijuky.jade.common.jicp.frontend.SplitMember
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.security.Login
import io.github.kijuky.jade.pekko.AgentContext
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.PlatformEntries
import org.apache.pekko.actor.typed.PostStop
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.time.Clock
import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.Promise

/** FrontEnd ごとに、Pekko のコンテナーとしてメインコンテナーに参加します。 */
private[pekko] object SplitJoining {
  private given ExecutionContext = ExecutionContext.parasitic

  def join(
      entries: PlatformEntries,
      leader: Endpoint,
      asked: Map[String, String],
      toFrontEnd: FrontCommand => Unit,
      security: Security,
      login: Option[Login]
  )(using Clock): Future[SplitContainer] = {
    val made = Promise[SplitContainer]()
    entries
      .join(leader, security, SplitContainer.forwardTo(made.future), login)
      .flatMap(member => {
        SplitContainer.welcome(Member(member), asked, toFrontEnd)
      })
      .andThen({ case result => made.complete(result) })
  }

  private final class Member(member: PekkoPlatform) extends SplitMember {
    def platformName: String = member.name

    def address: String = member.address

    def stateChanged(localName: LocalName, suspended: Boolean): Future[Unit] =
      member.stateChanged(localName, suspended)

    // PekkoPlatform の close は待つので、呼んだスレッドを止めないようにします
    def close(): Unit = {
      Future(member.close())(using ExecutionContext.global)
      ()
    }

    def spawnProxy(
        name: LocalName,
        received: AclMessage => Unit,
        killed: () => Unit
    ): Future[SplitMember.Proxy] = {
      val started = Promise[AgentContext]()
      val stopping = AtomicBoolean()
      val definition =
        PekkoAgent(context => {
          started.success(context)
          Behaviors
            .receiveMessage[AclMessage](message => {
              if (stopping.get()) Behaviors.stopped
              else {
                received(message)
                Behaviors.same
              }
            })
            .receiveSignal({ case (_, PostStop) =>
              killed()
              Behaviors.same
            })
        })
      member
        .spawn(name, definition)
        .flatMap(_ => started.future)
        .map(Proxy(_, stopping))
    }
  }

  private final class Proxy(context: AgentContext, stopping: AtomicBoolean)
      extends SplitMember.Proxy {

    def send(message: AclMessage): Unit = {
      context.send(message)
    }

    def subscribe(topic: AgentId, registered: Boolean): Future[Unit] =
      if (registered) context.register(topic) else context.deregister(topic)

    // 止める通知の代わりに、自分宛てに 1 通送ります
    def stop(): Unit = {
      stopping.set(true)
      context.send(AclMessage(Performative.Inform, Seq(context.id), "stop"))
    }
  }
}
