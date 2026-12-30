package io.github.kijuky.jade.common.jicp.replication

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.NodeRef
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.jicp.registry.ContainerRegistry
import io.github.kijuky.jade.common.jicp.registry.Registry
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.NodeId
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.runtime.TestEngine

import java.nio.file.Files
import java.nio.file.Path
import java.util.concurrent.ConcurrentLinkedQueue
import scala.concurrent.Await
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

/** 参加しているコンテナーを、ファイルに残します。 */
class RecoverySuite extends munit.FunSuite {
  private given TestEngine.type = TestEngine
  private given ExecutionContext = TestEngine.executionContext

  private val platformName = PlatformName("net")

  /** コマンドを送らずに、送り先のポートを `called` に残します。 */
  private final class RecordingLink extends JicpLink {
    val called: ConcurrentLinkedQueue[Int] = ConcurrentLinkedQueue[Int]()

    override val address: Endpoint = Endpoint.loopback(Port(1099))

    override def call(to: Endpoint, command: Command): Future[Command] = {
      called.add(to.port.number)
      Future.successful(Command.ok(Value.Null))
    }

    override def close(): Future[Unit] = Future.unit
  }

  private def node(number: Int): NodeRef =
    NodeRef(
      ContainerName(s"Container-$number"),
      NodeId(number),
      platformName,
      Seq(Endpoint.loopback(Port(2000 + number)))
    )

  private def registry(numbers: Int*): ContainerRegistry =
    ContainerRegistry(
      (_, _) => (),
      numbers.foldLeft(Registry())((found, number) => {
        found.add(node(number)).head
      })
    )

  private def recovery(registry: ContainerRegistry): Recovery =
    Recovery(platformName, registry, RecordingLink(), TestAgents)

  private def await[A](future: Future[A]): A =
    Await.result(future, 10.seconds)

  private def file(): Path =
    Files.createTempDirectory("recovery").resolve("containers")

  // 残したコンテナーを、別のメインコンテナーで呼び戻して調べます
  private def recalled(file: Path): Set[Int] = {
    val link = RecordingLink()
    val restarted = Recovery(platformName, registry(), link, TestAgents)
    await(restarted.persist(file))
    link.called.asScala.toSet
  }

  test("備え始めたときに参加しているコンテナーも、増減を待たずに残す") {
    val stored = file()
    await(recovery(registry(1, 2)).persist(stored))
    assertEquals(recalled(stored), Set(2001, 2002))
  }

  test("呼び戻しても戻る前のコンテナーは、備え始めても残したままにする") {
    val stored = file()
    await(recovery(registry(1, 2)).persist(stored))
    await(recovery(registry()).persist(stored))
    assertEquals(recalled(stored), Set(2001, 2002))
    await(recovery(registry(2, 3)).persist(stored))
    assertEquals(recalled(stored), Set(2001, 2002, 2003))
  }

  test("参加しているコンテナーは、残した一覧にあっても呼び戻さない") {
    val stored = file()
    await(recovery(registry(1, 2)).persist(stored))
    val link = RecordingLink()
    val successor = Recovery(platformName, registry(1), link, TestAgents)
    await(successor.persist(stored))
    assertEquals(link.called.asScala.toSeq, Seq(2002))
  }

  test("コンテナーが同時に増えても、すべて残す") {
    val stored = file()
    val containers = registry()
    val saving = recovery(containers)
    await(saving.persist(stored))
    val joining =
      (1 to 200).map(number => {
        Future({
          await(containers.add(node(number)))
          saving.save()
        })
      })
    await(Future.sequence(joining))
    assertEquals(recalled(stored).size, 200)
  }
}
