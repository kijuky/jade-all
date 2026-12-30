// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.replication

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.codec.RequestDecoder
import io.github.kijuky.jade.common.jicp.member.LocalNode
import io.github.kijuky.jade.common.jicp.member.ManagerDead
import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.HorizontalCommand
import io.github.kijuky.jade.common.jicp.protocol.NodeCommand
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.PlatformCommand
import io.github.kijuky.jade.common.jicp.protocol.ReplicationRequest
import io.github.kijuky.jade.common.jicp.protocol.Subscription
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.model.NodeId
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.runtime.Engine

import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.Promise
import scala.concurrent.duration.*

/** バックアップのメインコンテナーから、動いているメインコンテナーの状態をコピーして、監視します。
  *
  * JADE の PlatformManager のレプリケーションと、MainReplicationService のうち、バックアップの側の役目をします。
  * 相手は、JADE と Pekko のどちらのメインコンテナーでもかまいません。
  */
private[jade] final class Follower private (
    leader: LeaderLink,
    state: StandbyState,
    transport: JicpLink,
    node: LocalNode
)(using engine: Engine) {
  private given ExecutionContext = engine.executionContext

  private val registration =
    ReplicaRegistration(leader, state, transport, node)

  // 引き継いだ後は、このノードはバックアップに戻りません
  private val succeeded = AtomicBoolean()

  // 応答が続けて無くなると、最後の状態で完了します
  private def watch(platformName: PlatformName, left: Int): Future[Snapshot] =
    engine
      .after(Follower.interval)(leader.platform(PlatformCommand.Ping))
      .map(_ => Follower.attempts)
      .recover(_ => left - 1)
      .flatMap(remaining => {
        // 監視をやめた後は、完了させません
        if (node.exited) Future.never
        else if (remaining > 0) watch(platformName, remaining)
        else
          state.first.fold(succeed(platformName))(yieldTo(platformName, _))
      })

  private def succeed(platformName: PlatformName): Future[Snapshot] = {
    succeeded.set(true)
    Future.successful(
      state.snapshot(platformName, leader.endpoint, registration.name)
    )
  }

  // 先のバックアップが生きていれば、引き継ぎを任せます。引き継ぐと通知してくるまで待ちます
  private def yieldTo(
      platformName: PlatformName,
      first: NodeRef
  ): Future[Snapshot] = {
    val ping =
      Command(
        NodeCommand.PingNonBlocking.code,
        first.id,
        Seq(Value.Flag(false))
      )
    transport
      .callAll(first, ping)
      .map(_ => Follower.yielding)
      .recover(_ => {
        state.drop(first)
        Follower.attempts
      })
      .flatMap(watch(platformName, _))
  }

  /** 別のバックアップが引き継いだか、メインコンテナーが起動し直しました。
    *
    * 引き継いだバックアップは、こちらを知っているので、向き先を替えるだけです。起動し直した相手には、登録し直します。
    */
  private def switchTo(
      dead: TransportAddress,
      address: TransportAddress
  ): Unit = {
    leader.moveTo(address)
    // 引き継ぐのは、先頭のバックアップです
    if (dead != address) state.promoteFirst()
    else
      registration.register().failed.foreach(error => {
        engine.warn(s"cannot follow $address: $error")
      })
  }

  private def handle(command: Command): Future[Command] =
    if (command.objectId == NodeId.Platform) {
      state.replicate(command)
      Future.successful(Command.ok(Value.Null))
    } else
      node
        .ping(command)
        .getOrElse(command match {
          case ManagerDead(dead, notifying) =>
            // 残した一覧から呼び戻されて、引き継いだメインのバックアップとして登録し直さないようにします
            if (!succeeded.get())
              switchTo(TransportAddress(dead), TransportAddress(notifying))
            Future.successful(Command.ok(Value.Null))
          case _ => Future.successful(Command.ok(update(command)))
        })

  // エージェントの増減と、MTP、トピックの登録と、リングの問い合わせです
  private def update(command: Command): Value =
    command.params.headOption.fold(Value.Null)({
      case Value.Horizontal(Subscription(registration, registered)) =>
        state.subscribe(registration, registered)
        Value.Null
      case Value.Horizontal(horizontal) => answer(horizontal)
      case _                            => Value.Null
    })

  private def answer(command: HorizontalCommand): Value =
    RequestDecoder.decode(command) match {
      case ReplicationRequest.GetLabel   => Value.Number(state.label)
      case ReplicationRequest.GetAddress => Value.Text(registration.own)
      case found: ReplicationRequest     =>
        state.copy(found)
        Value.Null
      case _ => Value.Null
    }
}

private[jade] object Follower {
  private val interval = 1.second
  private val patience = 5.seconds
  private val attempts = 3

  // 先のバックアップが引き継ぐのを待つ回数です
  private val yielding = 15

  /** 監視しているメインコンテナーです。
    *
    * @param lost 応答しなくなると、最後に受け取った状態で完了します
    * @param leave ノードを終了します。バックアップを引き継いだ後は、そのメインコンテナーを閉じるときに呼びます
    */
  final case class Watching(
      lost: Future[Snapshot],
      leave: () => Future[Unit]
  )

  /** 状態を受け取れると、監視を始めます。
    *
    * @param bind このコンテナーが、メインコンテナーからのコマンドを受け付けるサーバーを作ります
    */
  def watch(leader: Endpoint, bind: JicpLink.Bind)(using
      engine: Engine
  ): Future[Follower.Watching] = {
    given ExecutionContext = engine.executionContext
    val node = LocalNode()
    val ready = Promise[Follower]()
    bind(command => ready.future.flatMap(_.handle(command)))
      .flatMap(transport => {
        val follower =
          Follower(
            LeaderLink(leader, transport, Follower.patience),
            StandbyState(transport.address),
            transport,
            node
          )
        ready.success(follower)
        follower.registration
          .register()
          .map(platformName => {
            // JADE のバックアップは、引き継いだ後もこのノードを監視するので、応答を続けます
            Follower.Watching(
              follower.watch(platformName, Follower.attempts),
              () => {
                node.exit()
                transport.close()
              }
            )
          })
      })
  }
}
