package io.github.kijuky.jade.original

import munit.TestOptions
import test.common.Test
import test.common.TesterAgent
import test.common.xml.TestDescriptor

import java.awt.GraphicsEnvironment
import scala.concurrent.duration.*

/** 公式の JADE のテストの 1 つのグループを、1 件ずつ munit のテストにします。
  *
  * `list` は、公式の枠組みの一覧のファイルです。一覧で `skip="true"` のテストは動かしません。
  */
abstract class TesterSuite(tester: Class[? <: TesterAgent], list: String)
    extends munit.FunSuite {
  // TesterProcess の期限より長くします
  override val munitTimeout: FiniteDuration = 5.minutes

  /** 失敗するとわかっているテストです。成功するようになると、こちらが失敗します。 */
  protected def failing: Set[String] =
    Set()

  /** 画面が無いと動かないテストです。 */
  protected def graphical: Set[String] =
    Set()

  /** まれに失敗するとわかっているテストです。失敗しても、スキップとして表示します。 */
  protected def unstable: Set[String] =
    Set()

  override def munitFlakyOK: Boolean =
    true

  private lazy val process = TesterProcess.start(tester)

  override def beforeAll(): Unit = {
    process
    ()
  }

  override def afterAll(): Unit =
    process.close()

  TestsList
    .read(list)
    .foreach(descriptor => {
      val name = descriptor.getName
      test(options(descriptor)) {
        val result = process.result(name)
        assume(!graphical(name) || !GraphicsEnvironment.isHeadless)
        val problem =
          result.fold(
            Some(_),
            found => {
              Option.when(found.code != Test.TEST_PASSED)(found.message)
            }
          )
        problem.foreach(message => fail(s"$message\n${process.output(name)}"))
      }
    })

  private def options(descriptor: TestDescriptor): TestOptions = {
    val named = TestOptions(descriptor.getName)
    if (descriptor.getSkip) named.ignore
    else if (failing(descriptor.getName)) named.fail
    else if (unstable(descriptor.getName)) named.flaky
    else named
  }
}
