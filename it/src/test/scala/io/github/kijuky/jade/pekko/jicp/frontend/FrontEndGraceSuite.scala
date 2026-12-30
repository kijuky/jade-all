package io.github.kijuky.jade.pekko.jicp.frontend

import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.jicp.codec.JicpPacket
import io.github.kijuky.jade.common.jicp.codec.PacketType
import io.github.kijuky.jade.common.jicp.frontend.FakeBackEnd
import io.github.kijuky.jade.common.jicp.frontend.FrontEndReplies
import io.github.kijuky.jade.common.jicp.frontend.FrontEndSessions
import io.github.kijuky.jade.common.model.MediatorId
import io.github.kijuky.jade.pekko.assembly.PekkoEngine
import org.apache.pekko.actor.typed.ActorSystem
import org.apache.pekko.actor.typed.scaladsl.Behaviors
import org.apache.pekko.stream.scaladsl.Sink
import org.apache.pekko.stream.scaladsl.Source
import org.apache.pekko.util.ByteString

import java.nio.charset.StandardCharsets
import java.util.concurrent.TimeUnit
import scala.concurrent.Await
import scala.concurrent.Future
import scala.concurrent.duration.*

/** 下りの接続が切れてからコンテナーを閉じるまでの猶予です。時間の経過が要るので、結合テストにしています。 */
class FrontEndGraceSuite extends munit.FunSuite {
  test("猶予は、最後の切断から数える") {
    val system = ActorSystem[Nothing](Behaviors.empty, "grace")
    try {
      given ActorSystem[?] = system
      given PekkoEngine = PekkoEngine(system)
      val backEnd = FakeBackEnd()
      val host = Host("localhost")
      val sessions =
        FrontEndSessions(host, (_, _) => Future.successful(backEnd))
      val id = MediatorId("one")
      val asked = "mediator-id=one#max-disconnection-time=2000"
      Await.result(
        sessions.start(
          JicpPacket(
            PacketType.CreateMediator,
            0,
            asked.getBytes(StandardCharsets.ISO_8859_1)
          )
        ),
        10.seconds
      )
      val connect =
        JicpPacket(
          PacketType.ConnectMediator,
          0,
          Array[Byte](1),
          None,
          Some(id)
        )
      def disconnect() =
        Await.result(
          Source
            .single(ByteString(connect.encode.toArray))
            .via(FrontEndFlows(FrontEndReplies(host, sessions)).flow)
            .runWith(Sink.ignore),
          10.seconds
        )
      disconnect()
      TimeUnit.MILLISECONDS.sleep(1200)
      disconnect()
      // 最初の切断の猶予は過ぎ、最後の切断の猶予は残っています
      TimeUnit.MILLISECONDS.sleep(1200)
      assert(sessions.get(id).isDefined)
      TimeUnit.MILLISECONDS.sleep(1500)
      assert(sessions.get(id).isEmpty)
    } finally system.terminate()
  }
}
