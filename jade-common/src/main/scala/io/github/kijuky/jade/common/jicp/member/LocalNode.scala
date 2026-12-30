// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.member

import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.NodeCommand
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.model.NodeId
import io.github.kijuky.jade.common.runtime.Engine

import java.util.concurrent.ThreadLocalRandom
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.Promise
import scala.concurrent.duration.*

/** こちらの JVM のノードです。ほかのコンテナーからの生存確認に答えます。 */
private[jade] final class LocalNode(using engine: Engine) {
  private given ExecutionContext = engine.executionContext

  // 0 はプラットフォーム管理の番号なので、使いません
  val id: NodeId =
    NodeId(ThreadLocalRandom.current().nextInt(1, Int.MaxValue))

  private val leaving = Promise[Boolean]()

  /** 生存確認なら応答を返します。
    *
    * 待つ確認は「終了したら true」を返すので、終了するまで保留し、しばらくしたら false を返します。
    */
  def ping(command: Command): Option[Future[Command]] =
    NodeCommand.of(command.code).collect {
      case NodeCommand.PingNonBlocking => Future.successful(flag(false))
      case NodeCommand.PingBlocking    => waitForExit.map(flag)
    }

  /** [[exit]] を呼んだかです。繰り返しの処理は、呼んだ後は続けません。 */
  def exited: Boolean = leaving.isCompleted

  def exit(): Unit = {
    leaving.trySuccess(true)
    ()
  }

  private def waitForExit: Future[Boolean] = {
    val timeout =
      engine.after(10.seconds)(Future.successful(false))
    Future.firstCompletedOf(Seq(leaving.future, timeout))
  }

  private def flag(value: Boolean): Command =
    Command.ok(Value.Flag(value))
}
