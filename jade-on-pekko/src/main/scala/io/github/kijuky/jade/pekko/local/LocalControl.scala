package io.github.kijuky.jade.pekko.local

import io.github.kijuky.jade.common.local.AgentControl
import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.pekko.PekkoAgentProvider
import io.github.kijuky.jade.pekko.PekkoPlatform
import org.apache.pekko.actor.typed.ActorRef
import org.apache.pekko.actor.typed.ActorSystem
import org.apache.pekko.actor.typed.Scheduler
import org.apache.pekko.actor.typed.scaladsl.AskPattern.*
import org.apache.pekko.pattern
import org.apache.pekko.util.Timeout

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.duration.*

/** このコンテナーのエージェントへの管理のコマンドです。 */
private[pekko] final class LocalControl(
    platform: PekkoPlatform,
    local: LocalDirectory,
    system: ActorSystem[?],
    guardian: ActorRef[Guardian.Request]
) extends AgentControl {
  private given ExecutionContext = system.executionContext
  private given Timeout = 10.seconds
  private given Scheduler = system.scheduler

  override def kill(localName: LocalName): Future[Boolean] =
    guardian.ask[Boolean](Guardian.Stop(localName, _))

  override def suspend(localName: LocalName): Future[Boolean] =
    Future.successful(local.suspend(localName))

  override def resume(localName: LocalName): Future[Boolean] =
    Future.successful(local.resume(localName))

  override def create(
      localName: LocalName,
      className: ClassName,
      arguments: Seq[String]
  ): Future[Unit] =
    Future(provider(className).agent(arguments))
      .flatMap(platform.spawn(localName, _))
      .map(_ => ())

  override def shutdown(): Unit = {
    // コマンドへの応答を返してから閉じます。閉じる処理は待つので、actor の dispatcher では動かしません
    pattern.after(1.second, system.classicSystem.scheduler)(
      Future(platform.close())(using ExecutionContext.global)
    )
    ()
  }

  private def provider(className: ClassName): PekkoAgentProvider =
    PekkoAgentProvider
      .find(className, system.dynamicAccess.classLoader)
      .getOrElse(sys.error(s"$className is not a PekkoAgentProvider"))
      .getDeclaredConstructor()
      .newInstance()
}
