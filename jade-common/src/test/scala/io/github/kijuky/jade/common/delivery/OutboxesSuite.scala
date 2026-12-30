package io.github.kijuky.jade.common.delivery

import io.github.kijuky.jade.common.runtime.TestEngine

import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.Await
import scala.concurrent.Future
import scala.concurrent.Promise
import scala.concurrent.duration.*

class OutboxesSuite extends munit.FunSuite {
  test("受け付けられなかった task は、理由を通知する") {
    val outboxes = Outboxes(TestEngine)
    val ran = AtomicInteger()
    val dropped = AtomicInteger()
    // 最初の task を終わらせずに、後ろを溜めます
    val gate = Promise[Unit]()
    val count = 5000
    (1 to count).foreach(_ => {
      outboxes.execute("peer", _ => dropped.incrementAndGet())(() => {
        ran.incrementAndGet()
        gate.future
      })
    })
    gate.success(())
    Await.result(outboxes.close(), 30.seconds)
    assert(dropped.get() > 0)
    assertEquals(ran.get() + dropped.get(), count)
  }

  test("送り終えた送り先は、残さない") {
    val outboxes = Outboxes(TestEngine)
    (1 to 100).foreach(number => {
      outboxes.execute(s"peer$number", sys.error)(() => Future.unit)
    })
    Await.result(outboxes.close(), 30.seconds)
    assertEquals(outboxes.destinations, 0)
  }
}
