// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.frontend

import io.github.kijuky.jade.common.concurrent.Gate
import io.github.kijuky.jade.common.jicp.protocol.NodeService
import io.github.kijuky.jade.common.local.AgentControl
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.LocalName

import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** FrontEnd のエージェントの代わりを持つ、1 つのコンテナーです。
  *
  * 代わりのエージェントは、受け取ったメッセージを FrontEnd に渡し、FrontEnd からの送信を代わりに行います。
  */
private[jade] final class SplitContainer private (
    member: SplitMember,
    toFrontEnd: FrontCommand => Unit
) extends BackEnd {
  private given ExecutionContext = ExecutionContext.parasitic

  private val closing = AtomicBoolean()
  private val proxies = ProxyAgents(member, toFrontEnd, () => closing.get())
  // 再通知の間に届いた、まだ知らないエージェントの送信です
  private val held = AtomicReference(Option.empty[Vector[(AclMessage, String)]])

  override def resynchronising(): Unit =
    held.set(Some(Vector.empty))

  override def resynchronised(): Unit = {
    held
      .getAndSet(None)
      .foreach(_.foreach((message, sender) => {
        proxies.context(LocalName(sender)).foreach(_.foreach(_.send(message)))
      }))
  }

  override def properties: Seq[(String, String)] = {
    val names =
      proxies.welcomed.map((asked, actual) => s"$asked:$actual").mkString(";")
    Seq("platform-id" -> member.platformName, "addresses" -> member.address) ++
      Option.when(names.nonEmpty)("agents" -> names)
  }

  override def handle(command: FrontCommand): Future[FrontCommand] = {
    val done = FrontCommand.ok(FrontValue.Null)
    (command.code, command.params) match {
      case (FrontCode.BornAgent, Seq(FrontValue.Text(name))) =>
        // 再通知は繰り返されるので、居るエージェントはそのままにします
        val known = held.get().isDefined && proxies.contains(LocalName(name))
        (if (known) Future.unit else proxies.birth(LocalName(name))).map(_ => {
          FrontCommand.ok(FrontValue.Text(name))
        })
      case (FrontCode.DeadAgent, Seq(FrontValue.Text(name))) =>
        proxies.dead(LocalName(name))
        Future.successful(done)
      case (
            FrontCode.MessageOut,
            Seq(FrontValue.Message(message), FrontValue.Text(sender))
          ) =>
        proxies
          .context(LocalName(sender))
          .fold(
            Future.successful(
              if (hold(message, LocalName(sender))) done
              else FrontCommand.refused(s"no agent $sender")
            )
          )(_.map(proxy => {
            proxy.send(message)
            done
          }))
      case (
            FrontCode.ServiceInvocation,
            Seq(
              FrontValue.Text(actor),
              FrontValue.Text(NodeService.Topics.wire),
              FrontValue.Text(method),
              FrontValue.Agent(topic)
            )
          ) =>
        subscribe(LocalName(actor), topic, method == "register").map(_ => done)
      case (FrontCode.SuspendedAgent, Seq(FrontValue.Text(name))) =>
        member.stateChanged(LocalName(name), true).map(_ => done)
      case (FrontCode.ResumedAgent, Seq(FrontValue.Text(name))) =>
        member.stateChanged(LocalName(name), false).map(_ => done)
      case (code, _) =>
        Future.successful(FrontCommand.refused(s"unsupported command $code"))
    }
  }

  private def hold(message: AclMessage, sender: LocalName): Boolean =
    held
      .getAndUpdate(_.map(_ :+ (message -> sender)))
      .isDefined

  private def subscribe(
      actor: LocalName,
      topic: AgentId,
      registered: Boolean
  ): Future[Unit] =
    proxies
      .context(LocalName(actor))
      .fold(Future.failed(IllegalStateException(s"no agent $actor")))(
        _.flatMap(_.subscribe(topic, registered))
      )

  /** AMS の create-agent は、FrontEnd に起動させます。起動すると、FrontEnd が通知してきます。 */
  def create(
      name: LocalName,
      className: ClassName,
      arguments: Seq[String]
  ): Future[Unit] = {
    toFrontEnd(
      FrontCommand(
        FrontCode.CreateAgent,
        Seq(
          FrontValue.Text(name),
          FrontValue.Text(className),
          FrontValue.Texts(arguments)
        )
      )
    )
    Future.unit
  }

  /** ほかのコンテナーからの中断と再開を、FrontEnd のエージェントにも行わせます。 */
  def changed(name: LocalName, suspended: Boolean): Unit = {
    val code =
      if (suspended) FrontCode.SuspendAgent else FrontCode.ResumeAgent
    toFrontEnd(FrontCommand(code, Seq(FrontValue.Text(name))))
  }

  override def close(): Unit = {
    if (closing.compareAndSet(false, true)) {
      member.close()
    }
  }
}

private[jade] object SplitContainer {

  /** AMS からの、エージェントの作成と、中断と再開を、できあがる `made` から FrontEnd に回します。
    *
    * 参加してからできあがるまでに来た中断と再開は、できあがってから、来た順に回します。
    */
  def forwardTo(
      made: Future[SplitContainer]
  )(control: AgentControl): AgentControl = {
    given ExecutionContext = ExecutionContext.parasitic
    val whenMade = Gate(made)
    control.forwarding(
      (name, className, arguments) => {
        made.flatMap(_.create(LocalName(name), ClassName(className), arguments))
      },
      (name, suspended) => {
        whenMade.pass(_.changed(LocalName(name), suspended))
      }
    )
  }

  /** 参加した `member` を BackEnd にして、依頼にあった最初のエージェントの代わりを起動します。 */
  def welcome(
      member: SplitMember,
      asked: Map[String, String],
      toFrontEnd: FrontCommand => Unit
  ): Future[SplitContainer] = {
    val container = SplitContainer(member, toFrontEnd)
    val specifiers =
      asked.get("agents").toSeq.flatMap(_.split(';')).filter(_.nonEmpty)
    container.proxies
      .welcome(specifiers)
      .map(_ => container)(using ExecutionContext.parasitic)
  }
}
