package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.actor.typed.PostStop
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.net.Socket
import java.net.URI
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicBoolean
import scala.annotation.tailrec
import scala.concurrent.duration.*
import scala.util.Try
import scala.util.Using

/** 利用する側が持つ `ActorSystem` の上で使います。 */
class ExternalSystemSuite extends munit.FunSuite {
  private val host =
    FunFixture[ActorSystem](
      _ => ActorSystem("host"),
      system => {
        ContainerTools.await(system.terminate())
        ()
      }
    )

  private val anyPort = Endpoint.loopback(Port.Any)

  private def startOn(system: ActorSystem, port: Port): PekkoPlatform =
    ContainerTools.await(
      PekkoPlatform.on(system).start(PlatformName("external"), port)
    )

  private def httpPort(platform: PekkoPlatform): Int =
    URI(platform.address).getPort

  // このプラットフォームが起動した actor が残っているかを調べます
  private def leftovers(system: ActorSystem): Boolean =
    Try(
      ContainerTools.await(
        system.actorSelection("/system/jade-*").resolveOne(1.second)
      )
    ).isSuccess

  @tailrec
  private def eventually(tries: Int)(done: () => Boolean): Boolean =
    done() || (tries > 0 && {
      TimeUnit.MILLISECONDS.sleep(100)
      eventually(tries - 1)(done)
    })

  // 待ち受けが無ければ、接続は拒否されます
  private def free(port: Int): Boolean =
    Try(Socket("127.0.0.1", port).close()).isFailure

  host.test("閉じても ActorSystem は止めず、エージェントと actor と待ち受けは残さない")(system => {
    val platform = startOn(system, Port.Any)
    val stopped = LinkedBlockingQueue[String]()
    val agent =
      PekkoAgent(_ => {
        Behaviors
          .receiveMessage[AclMessage](_ => Behaviors.same)
          .receiveSignal { case (_, PostStop) =>
            stopped.put("stopped")
            Behaviors.same
          }
      })
    ContainerTools.await(platform.spawn(LocalName("agent"), agent))
    val port = httpPort(platform)
    assert(leftovers(system))

    platform.close()

    assertEquals(stopped.poll(10, TimeUnit.SECONDS), "stopped")
    assert(eventually(50)(() => !leftovers(system)), "actors remain")
    assert(eventually(50)(() => free(port)), s"port $port is still in use")
    assert(!system.whenTerminated.isCompleted)
    // 同じ ActorSystem と同じポートで、もう一度起動できます
    startOn(system, Port(port)).close()
  })

  host.test("同じ ActorSystem のメインと参加したコンテナーで、メッセージを往復させる")(system => {
    val entries = PekkoPlatform.on(system)
    val main =
      ContainerTools.await(entries.main(PlatformName("net"), port = Port.Any))
    val member =
      ContainerTools.await(
        entries.join(Endpoint.loopback(ContainerTools.joinPort(main)))
      )
    val answer = LinkedBlockingQueue[String]()
    ContainerTools.await(
      member.spawn(LocalName("echo"), ContainerTools.echo)
    )
    val asker =
      PekkoAgent(context => {
        val to = main.agentId(LocalName("echo"))
        context.send(AclMessage(Performative.Request, Seq(to), "hello"))
        Behaviors.receiveMessage[AclMessage](message => {
          answer.put(message.content)
          Behaviors.same
        })
      })
    ContainerTools.await(main.spawn(LocalName("asker"), asker))

    assert(Option(answer.poll(30, TimeUnit.SECONDS)).nonEmpty)

    member.close()
    main.close()
    assert(eventually(50)(() => !leftovers(system)), "actors remain")
  })

  host.test("close は、エージェントが止まり終えてから返る")(system => {
    val platform = startOn(system, Port.Any)
    val stopped = AtomicBoolean(false)
    val agent =
      PekkoAgent(_ => {
        Behaviors
          .receiveMessage[AclMessage](_ => Behaviors.same)
          .receiveSignal { case (_, PostStop) =>
            TimeUnit.SECONDS.sleep(1)
            stopped.set(true)
            Behaviors.same
          }
      })
    ContainerTools.await(platform.spawn(LocalName("slow"), agent))

    platform.close()

    assert(stopped.get())
  })

  host.test("起動に失敗しても、ActorSystem は止めない")(system => {
    val first = startOn(system, Port.Any)
    val used = Port(httpPort(first))

    val second =
      Try(
        ContainerTools.await(
          PekkoPlatform.on(system).start(PlatformName("second"), used)
        )
      )

    assert(second.isFailure)
    assert(!system.whenTerminated.isCompleted)

    // メインは、コンテナーのエンドポイントを開いた後で失敗します。開いたエンドポイントは残しません
    val containers = ContainerTools.freePort
    val main =
      Try(
        ContainerTools.await(
          PekkoPlatform
            .on(system)
            .main(
              PlatformName("third"),
              Endpoint.loopback(containers),
              used,
              100
            )
        )
      )
    assert(main.isFailure)
    // 失敗が返った時点で、閉じ終えています
    assert(free(containers.number), s"port $containers is still in use")
    first.close()
    assert(eventually(50)(() => !leftovers(system)), "actors remain")
  })

  host.test("バックアップのメインと FrontEnd のエンドポイントも、ActorSystem を止めない")(system => {
    val main =
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("net"), port = Port.Any)
      )
    val leader = Endpoint.loopback(ContainerTools.joinPort(main))
    val standby =
      ContainerTools.await(
        PekkoPlatform.on(system).standby(leader, Port.Any)
      )
    val frontEnds =
      ContainerTools.await(FrontEnds.on(system).serve(leader, anyPort))

    standby.close()
    frontEnds.close()
    // 閉じたバックアップは監視をやめていて、引き継ぎません
    TimeUnit.SECONDS.sleep(8)
    assert(!standby.takenOver.isCompleted)
    main.close()

    assert(eventually(50)(() => !leftovers(system)), "actors remain")
    assert(!system.whenTerminated.isCompleted)
  })

  host.test("ActorSystem が終了した後でも、FrontEnd のエンドポイントを閉じられる")(system => {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("net"), port = Port.Any)
      )
    )(main => {
      val leader = Endpoint.loopback(ContainerTools.joinPort(main))
      val frontEnds =
        ContainerTools.await(FrontEnds.on(system).serve(leader, anyPort))
      ContainerTools.await(system.terminate())

      frontEnds.close()
    })
  })

  host.test("ActorSystem を終了すると、プラットフォームは先に閉じる")(system => {
    val platform = startOn(system, Port.Any)
    val port = httpPort(platform)

    ContainerTools.await(system.terminate())

    ContainerTools.await(platform.whenClosed)
    assert(eventually(50)(() => free(port)), s"port $port is still in use")
  })
}
