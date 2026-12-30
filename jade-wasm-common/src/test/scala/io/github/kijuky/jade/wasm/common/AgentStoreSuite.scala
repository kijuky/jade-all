package io.github.kijuky.jade.wasm.common

import scodec.bits.ByteVector

import java.nio.file.Files
import scala.util.Using

/** ファイルに残す場所です。 */
class AgentStoreSuite extends munit.FunSuite {
  private val data = ByteVector(1, 2, 3)

  test("書いたものは、閉じて開き直しても残り、書きかけのものは読まない") {
    val directory = Files.createTempDirectory("store")
    Using.resource(AgentStore.directory(directory))(store => {
      store.write("a", data)
      store.write("a", data ++ data)
      store.write("b", data)
      store.remove("b")
      store.remove("c")
      // 同時に 2 つのホストからは使えません
      intercept[IllegalStateException](AgentStore.directory(directory))
    })
    Files.write(directory.resolve("d.tmp"), data.toArray)
    Using.resource(AgentStore.directory(directory))(store => {
      assertEquals(store.read(), Map("a" -> (data ++ data)))
    })
  }

  // JADE は、エージェントの状態を変えるときに、スレッドに割り込みます
  test("割り込まれたスレッドでも書け、割り込みは残る") {
    val directory = Files.createTempDirectory("store")
    Using.resource(AgentStore.directory(directory))(store => {
      Thread.currentThread.interrupt()
      store.write("a", data)
      assert(Thread.interrupted())
      assertEquals(store.read(), Map("a" -> data))
    })
  }
}
