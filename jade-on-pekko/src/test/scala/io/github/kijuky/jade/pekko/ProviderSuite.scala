package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.pekko.EchoProvider

import java.util.concurrent.atomic.AtomicInteger

/** Intruder が初期化された回数です。 */
object IntruderCount {
  val initialized: AtomicInteger = AtomicInteger()
}

/** 初期化すると回数が増える、PekkoAgentProvider ではないクラスです。 */
object Intruder {
  IntruderCount.initialized.incrementAndGet()
}

/** PekkoAgentProvider でないクラスは、名前を指定されても初期化しません。 */
class ProviderSuite extends munit.FunSuite {

  test("PekkoAgentProvider でないクラスは、初期化しない") {
    // Intruder をここで参照すると初期化されるので、名前は文字列で組み立てます
    val name = ClassName(s"${getClass.getPackageName}.Intruder$$")

    assertEquals(PekkoAgentProvider.find(name, getClass.getClassLoader), None)
    assertEquals(IntruderCount.initialized.get(), 0)
    // この名前が Intruder を指していることを確かめます
    Class.forName(name)
    assertEquals(IntruderCount.initialized.get(), 1)
  }

  test("PekkoAgentProvider のクラスは見つかる") {
    val name = ClassName(classOf[EchoProvider].getName)

    assert(PekkoAgentProvider.find(name, getClass.getClassLoader).nonEmpty)
  }
}
