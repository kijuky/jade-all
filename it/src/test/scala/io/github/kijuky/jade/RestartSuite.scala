package io.github.kijuky.jade

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.cluster.JadeTools
import jade.core.Profile
import jade.core.Runtime as JadeRuntime
import jade.wrapper.AgentContainer

import java.net.ServerSocket
import java.util.logging.Level
import java.util.logging.Logger
import scala.concurrent.Await
import scala.concurrent.Promise
import scala.concurrent.duration.*
import scala.util.Using

/** 同じ JVM で JADE を終えて、すぐに次のメインコンテナーを起動します。 */
class RestartSuite extends munit.FunSuite {
  override val munitTimeout: FiniteDuration = 90.seconds

  // 前の JADE は、終わりを通知してから 1 秒後にクリーンアップをしていました
  private val Cleanup = 1500L

  private def start(name: String, port: Port): AgentContainer = {
    val profile = JadeTools.profile(true, port)
    profile.setParameter(Profile.PLATFORM_ID, name)
    val runtime = JadeRuntime.instance()
    runtime.setCloseVM(false)
    Option(runtime.createMainContainer(profile))
      .getOrElse(fail(s"$name did not start"))
  }

  // 終わりの通知を待つだけで、クリーンアップは待ちません
  private def stop(main: AgentContainer): Unit = {
    val stopped = Promise[Unit]()
    JadeRuntime.instance().invokeOnTermination(() => stopped.success(()))
    main.getPlatformController.kill()
    Await.result(stopped.future, 30.seconds)
  }

  // ほかのコンテナーが残るので、JADE 全体の終わりの通知は来ません。kill は終わるまで戻りません
  private def stopOnly(container: AgentContainer): Unit = {
    container.kill()
  }

  private def joined(port: Port): String =
    Using.resource(
      ContainerTools.await(PekkoPlatform.join(Endpoint.loopback(port)))
    )(_.name.toString)

  override def beforeAll(): Unit = {
    Logger.getLogger("").setLevel(Level.OFF)
    JadeTools.awaitClosed()
  }

  test("同じポートですぐに起動し直しても、ほかのコンテナーが参加できる") {
    val port = ContainerTools.freePort
    stop(start("net", port))

    val again = start("net", port)
    Thread.sleep(Cleanup)

    assertEquals(joined(port), "net")
    stop(again)
  }

  test("別の名前とポートですぐに起動しても、前のポートを閉じて、参加できる") {
    val (before, after) = (ContainerTools.freePort, ContainerTools.freePort)
    stop(start("before", before))

    val next = start("after", after)
    Thread.sleep(Cleanup)

    assertEquals(joined(after), "after")
    ServerSocket(before.number).close()
    stop(next)
  }

  test("別のコンテナーが動いている JVM でも、メインコンテナーをすぐに起動し直せる") {
    val port = ContainerTools.freePort
    val main = start("net", port)
    val other =
      JadeRuntime.instance().createAgentContainer(
        JadeTools.profile(false, port)
      )
    stopOnly(main)

    val again = start("net", port)
    Thread.sleep(Cleanup)

    assertEquals(joined(port), "net")
    other.kill()
    stop(again)
  }
}
