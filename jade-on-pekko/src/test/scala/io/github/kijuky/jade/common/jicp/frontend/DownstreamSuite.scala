package io.github.kijuky.jade.common.jicp.frontend

import scodec.bits.ByteVector

import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicInteger

class DownstreamSuite extends munit.FunSuite {
  test("取っておいたコマンドを送り切れない接続は、切る") {
    val offered = AtomicInteger()
    val completed = AtomicBoolean()
    val pipe =
      new Downstream.Pipe {
        override def offer(frame: ByteVector): Boolean =
          offered.incrementAndGet() <= 10

        override def complete(): Unit = completed.set(true)
      }
    val downstream = Downstream(0)
    (1 to 20).foreach(_ => {
      downstream.send(FrontCommand(FrontCode.Synch, Nil))
    })
    downstream.attach(pipe)
    assert(completed.get())
  }
}
