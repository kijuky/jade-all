package io.github.kijuky.jade.pekko.concurrent

import io.github.kijuky.jade.common.concurrent.Conditions.*

import scala.concurrent.ExecutionContext.Implicits.*
import scala.concurrent.Future

class ConditionsSuite extends munit.FunSuite {

  private def unused: Future[Boolean] = fail("evaluated")

  test("&& は、前が false なら後を実行しない") {
    (Future(false) && unused).map(assertEquals(_, false))
  }

  test("|| は、前が true なら後を実行しない") {
    (Future(true) || unused).map(assertEquals(_, true))
  }

  test("続きを実行したときは、後の値になる") {
    (Future(true) && Future(false) || Future(true)).map(assertEquals(_, true))
  }
}
