package io.github.kijuky.jade.common.concurrent

import java.util.concurrent.CountDownLatch
import java.util.concurrent.LinkedBlockingQueue
import scala.concurrent.Await
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.Promise
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

class GateSuite extends munit.FunSuite {

  test("できあがるまで溜めて、来た順に渡し、その後はすぐに渡す") {
    val made = Promise[String]()
    val gate = Gate(made.future)
    val got = LinkedBlockingQueue[String]()
    (1 to 10).foreach(number => gate.pass(value => got.put(s"$value$number")))
    assertEquals(got.size, 0)
    made.success("a")
    gate.pass(value => got.put(s"${value}11"))
    assertEquals(got.asScala.toSeq, (1 to 11).map(number => s"a$number"))
  }

  test("溜めた分を渡している間に来たものは、追い越さない") {
    given ExecutionContext = ExecutionContext.global
    val made = Promise[Unit]()
    val gate = Gate(made.future)
    val got = LinkedBlockingQueue[Int]()
    val draining = CountDownLatch(1)
    val arrived = CountDownLatch(1)
    gate.pass(_ => {
      draining.countDown()
      arrived.await()
      got.put(1)
      // 渡している処理の中から来たものも、後ろに並びます
      gate.pass(_ => got.put(4))
    })
    gate.pass(_ => got.put(2))
    val opened = Future(made.success(()))
    draining.await()
    gate.pass(_ => got.put(3))
    arrived.countDown()
    Await.result(opened, 10.seconds)
    assertEquals(got.asScala.toSeq, Seq(1, 2, 3, 4))
  }
}
