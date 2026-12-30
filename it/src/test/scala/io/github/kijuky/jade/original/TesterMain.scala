package io.github.kijuky.jade.original

import jade.core.Profile
import jade.core.ProfileImpl
import jade.core.Runtime as JadeRuntime
import jade.util.leap.ArrayList
import jade.wrapper.AgentContainer
import test.common.JadeController
import test.common.Test
import test.common.TestUtility
import test.common.testSuite.TestSuiteAgent

import java.io.FileDescriptor
import java.io.FileOutputStream
import java.io.PrintStream
import java.nio.charset.StandardCharsets
import scala.util.Try

/** [[TesterProcess]] が別の JVM で動かします。引数は、Tester のクラス名と、ログのファイルです。
  *
  * 標準出力には結果だけを書き、JADE と公式のテストの出力はログに書きます。
  */
private[original] object TesterMain {
  // 公式の画面が起動するものと同じです。ただし、画面を開く RMA の代わりに、同じ名前の空のエージェントを置きます。
  // エージェントの数を数えるテストがあるためです
  private val MainOptions =
    Seq(
      "-nomtp",
      s"-local-port ${Test.DEFAULT_PORT}",
      s"-services ${TestSuiteAgent.MAIN_SERVICES}",
      s"-name ${TestSuiteAgent.TEST_PLATFORM_NAME}",
      "-jade_domain_df_autocleanup true",
      "rma:jade.core.Agent"
    ).mkString(" ")

  private val ContainerServices =
    Seq(
      "jade.core.event.NotificationService",
      "jade.core.mobility.AgentMobilityService",
      "jade.core.replication.AddressNotificationService",
      "jade.core.messaging.TopicManagementService"
    ).mkString(";")

  def main(arguments: Array[String]): Unit = {
    val results =
      PrintStream(
        FileOutputStream(FileDescriptor.out),
        true,
        StandardCharsets.UTF_8
      )
    val log = PrintStream(FileOutputStream(arguments(1)), true)
    System.setOut(log)
    System.setErr(log)
    val report: TesterResult => Unit = result => results.println(result.line)
    Try(start(arguments(0), report)).failed.foreach(error => {
      error.printStackTrace()
      finish()
    })
  }

  private def start(tester: String, report: TesterResult => Unit): Unit = {
    TestSuiteAgent.mainController = startMain()
    val arguments = Array[AnyRef](tester, report, () => finish())
    startContainer()
      .createNewAgent(
        "test-suite",
        classOf[TesterController].getName,
        arguments
      )
      .start()
  }

  private def startMain(): JadeController =
    TestUtility.launchJadeInstance(
      "Main",
      None.orNull,
      MainOptions,
      None.orNull
    )

  private def startContainer(): AgentContainer = {
    val profile = ProfileImpl(None.orNull, Test.DEFAULT_PORT, None.orNull)
    profile.setParameter(Profile.MAIN, false.toString)
    profile.setParameter(Profile.SERVICES, ContainerServices)
    profile.setSpecifiers(Profile.MTPS, ArrayList())
    JadeRuntime.instance().createAgentContainer(profile)
  }

  // テストが起動した JADE が残っていても終わります
  private def finish(): Unit = {
    ProcessHandle
      .current()
      .descendants()
      .forEach(child => { child.destroyForcibly(); () })
    Runtime.getRuntime.halt(0)
  }
}
