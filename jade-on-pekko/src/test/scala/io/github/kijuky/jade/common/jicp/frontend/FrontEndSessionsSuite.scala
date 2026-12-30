package io.github.kijuky.jade.common.jicp.frontend

import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.jicp.codec.JicpPacket
import io.github.kijuky.jade.common.jicp.codec.PacketType
import io.github.kijuky.jade.common.runtime.Engine

import java.nio.charset.StandardCharsets
import scala.concurrent.Await
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.Promise
import scala.concurrent.duration.*

class FrontEndSessionsSuite extends munit.FunSuite {
  // 時間の経過は使わないので、後で始める処理は動かしません
  private given Engine =
    new Engine {
      override def executionContext: ExecutionContext = ExecutionContext.global

      override def after[A](delay: FiniteDuration)(
          task: => Future[A]
      ): Future[A] = Future.never

      override def warn(message: String): Unit = ()
    }

  test("同じ mediator-id の作成が重なっても、BackEnd は残らない") {
    val made = Seq.fill(2)(Promise[BackEnd]())
    val waiting = made.iterator
    val sessions =
      FrontEndSessions(Host("localhost"), (_, _) => waiting.next().future)
    val request =
      JicpPacket(
        PacketType.CreateMediator,
        0,
        "mediator-id=one".getBytes(StandardCharsets.ISO_8859_1)
      )
    val started = made.map(_ => sessions.start(request))
    val backEnds =
      made.map(promise => {
        val backEnd = FakeBackEnd()
        promise.success(backEnd)
        backEnd
      })
    started.foreach(Await.result(_, 10.seconds))
    sessions.endAll()
    assertEquals(backEnds.map(_.closed.get()), Seq(true, true))
  }
}
