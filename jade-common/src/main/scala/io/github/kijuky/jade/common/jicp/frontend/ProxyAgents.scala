// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.frontend

import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.LocalName

import java.util.concurrent.atomic.AtomicBoolean
import scala.collection.concurrent.TrieMap
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Failure

/** FrontEnd のエージェントの、代わりのエージェントです。
  *
  * 受け取ったメッセージは FrontEnd に渡します。
  *
  * @param closing コンテナーを閉じているかです
  */
private[jade] final class ProxyAgents(
    member: SplitMember,
    toFrontEnd: FrontCommand => Unit,
    closing: () => Boolean
) {
  private given ExecutionContext = ExecutionContext.parasitic

  private val agents = TrieMap.empty[String, ProxyAgents.Entry]
  private val born = TrieMap.empty[String, String]

  def contains(name: LocalName): Boolean =
    agents.contains(AgentName.key(name))

  def context(name: LocalName): Option[Future[SplitMember.Proxy]] =
    agents.get(AgentName.key(name)).map(_.proxy)

  /** FrontEnd で終了したエージェントの、代わりを止めます。 */
  def dead(name: LocalName): Unit =
    agents
      .remove(AgentName.key(name))
      .foreach(entry => {
        entry.stopped.set(true)
        entry.proxy.foreach(_.stop())
      })

  /** 依頼にあって起動できた、最初のエージェントです。頼まれた名前と、実際の名前の組です。 */
  def welcomed: Seq[(String, String)] =
    born.toSeq

  /** 代わりのエージェントを起動します。 */
  def birth(name: LocalName): Future[Unit] = {
    val stopped = AtomicBoolean()
    val proxy =
      member.spawnProxy(
        name,
        message => {
          if (!stopped.get())
            toFrontEnd(
              FrontCommand(
                FrontCode.MessageIn,
                Seq(FrontValue.Message(message), FrontValue.Text(name))
              )
            )
        },
        () => {
          // AMS の kill-agent で止まったときは、FrontEnd にも終了させます
          if (!stopped.get() && !closing()) {
            agents.remove(AgentName.key(name))
            toFrontEnd(
              FrontCommand(FrontCode.KillAgent, Seq(FrontValue.Text(name)))
            )
          }
        }
      )
    agents.put(AgentName.key(name), ProxyAgents.Entry(proxy, stopped))
    proxy
      .map(_ => ())
      .andThen({ case Failure(_) =>
        agents.remove(AgentName.key(name))
      })
  }

  /** 依頼にあった最初のエージェントを起動します。起動できないものは、飛ばします。 */
  def welcome(specifiers: Seq[String]): Future[Unit] =
    specifiers.foldLeft(Future.unit)((previous, specifier) => {
      val asked = specifier.takeWhile(_ != ':')
      previous.flatMap(_ => {
        birth(LocalName(asked))
          .map(_ => {
            born.put(asked, asked)
            ()
          })
          .recover(_ => ())
      })
    })
}

private[jade] object ProxyAgents {

  /** @param stopped FrontEnd が終了を通知したので、止めている代わりです */
  final case class Entry(
      proxy: Future[SplitMember.Proxy],
      stopped: AtomicBoolean
  )
}
