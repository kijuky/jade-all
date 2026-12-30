package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.zio.mtp.Mtp
import io.github.kijuky.jade.zio.mtp.MtpProvider
import zio.Exit
import zio.Promise
import zio.Queue
import zio.Ref
import zio.Scope
import zio.Task
import zio.UIO
import zio.ZEnvironment
import zio.ZIO

import java.io.IOException

/** プラットフォームに、HTTP のほかの MTP を足します。 */
class InstallSuite extends munit.FunSuite {
  private val address = TransportAddress("test:here")

  /** `test:` で始まるアドレスに送り、送ったものを `sent` に、起きたことを `events` に入れます。始めると、すぐに 1 通届きます。 */
  private final class TestMtp(
      sent: Queue[AclMessage],
      events: Ref[Vector[String]]
  ) extends Mtp
      with MtpProvider {

    override def handles(address: TransportAddress): Boolean =
      address.startsWith("test:")

    override def send(
        address: TransportAddress,
        to: AgentId,
        message: AclMessage
    ): Task[Unit] =
      sent.offer(message).unit

    override def open(
        inbound: (AclMessage, Seq[AgentId]) => UIO[Unit]
    ): ZIO[Scope, Throwable, (Mtp, TransportAddress)] = {
      val echo = AgentId("echo@zio")
      val request =
        AclMessage(Performative.Request, Seq(echo), "hello")
          .copy(sender = Some(AgentId("far@other", Seq(address))))
      ZIO.addFinalizer(events.update(_ :+ "mtp closed")) *>
        inbound(request, Seq(echo)).forkScoped.as((this, address))
    }
  }

  private def testMtp =
    for {
      sent <- Queue.unbounded[AclMessage]
      events <- Ref.make(Vector.empty[String])
    } yield (sent, events, TestMtp(sent, events))

  test("足した MTP で届いたメッセージを配り、その MTP のアドレスに返事を送る") {
    val replied =
      ZioTesting.run(
        testMtp.flatMap((sent, _, mtp) => {
          for {
            platform <- ZioPlatform.local(PlatformName("zio"))
            _ <- platform.spawn(LocalName("echo"), ZioTesting.echo("zio"))
            installed <- platform.install(mtp)
            reply <- sent.take
          } yield (installed, reply.content)
        })
      )
    assertEquals(replied, (address, "zio:hello"))
  }

  test("送れる MTP が無いアドレスだけの宛先には、AMS の FAILURE を返す") {
    val reply =
      ZioTesting.run(for {
        platform <- ZioPlatform.local(PlatformName("zio"))
        to = AgentId("far@other", Seq(address))
        reply <- ZioTesting.asks(platform, "asker", to)
      } yield reply)
    assertEquals(reply.exists(_.contains("no MTP for this address")), true)
  }

  test("プラットフォームを閉じると、エージェントを止めてから、足した MTP を閉じる") {
    val events =
      ZioTesting.run(
        testMtp.flatMap((_, events, mtp) => {
          for {
            started <- Promise.make[Nothing, Unit]
            leaving =
              ZioAgent(_ => {
                ZIO.addFinalizer(events.update(_ :+ "agent stopped")) *>
                  started.succeed(()) *> ZIO.never
              })
            scope <- Scope.make
            platform <-
              ZioPlatform
                .local(PlatformName("zio"))
                .provideEnvironment(ZEnvironment(scope))
            _ <- platform.install(mtp)
            _ <- platform.spawn(LocalName("leaving"), leaving)
            // 起動してすぐに止めると、終わりの処理を登録する前に止まることがあります
            _ <- started.await
            _ <- platform.spawn(LocalName("echo"), ZioTesting.echo("zio"))
            _ <-
              ZioTesting.asks(
                platform,
                "a",
                platform.agentId(LocalName("echo"))
              )
            _ <- scope.close(Exit.unit)
            found <- events.getAndUpdate(identity)
          } yield found
        })
      )
    assertEquals(events, Vector("agent stopped", "mtp closed"))
  }

  test("始められなかった MTP は、途中まで作ったものを残さない") {
    val result =
      ZioTesting.run(for {
        events <- Ref.make(Vector.empty[String])
        failing: MtpProvider =
          _ => {
            ZIO.addFinalizer(events.update(_ :+ "closed")) *>
              ZIO.fail(IOException("in use"))
          }
        platform <- ZioPlatform.local(PlatformName("zio"))
        installed <- platform.install(failing).either
        closed <- events.getAndUpdate(identity)
      } yield (installed.left.map(_.getMessage), closed))
    assertEquals(result, (Left("in use"), Vector("closed")))
  }
}
