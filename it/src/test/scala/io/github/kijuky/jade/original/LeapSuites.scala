package io.github.kijuky.jade.original

import jade.core.Agent
import test.common.Test
import test.common.TestGroup
import test.common.TestUtility
import test.common.TesterAgent
import test.leap.LEAPTesterAgent

/** 公式の `LEAPTesterAgent` は、分割コンテナーを手でつないで名前を入力するように頼みます。ここでは自動でつなぎます。 */
private[original] abstract class LeapTester(list: String, to: String)
    extends TesterAgent {
  protected def getTestGroup: TestGroup =
    new TestGroup(list) {
      private lazy val light =
        TestUtility.launchSplitJadeInstance(
          "Light",
          None.orNull,
          s"-host ${TestUtility.getLocalHostName} $to"
        )

      override protected def initialize(agent: Agent): Unit = {
        LEAPTesterAgent.mediatorController =
          TestUtility.launchJadeInstance(
            "Mediator",
            None.orNull,
            Seq(
              "-container",
              s"-local-port ${LEAPTesterAgent.MEDIATOR_LOCAL_PORT}",
              s"-services ${LEAPTesterAgent.MEDIATOR_SERVICES}",
              "-jade_imtp_leap_nio_BEManagementService_serversstartwait 0"
            ).mkString(" "),
            None.orNull
          )
        setArgument(LEAPTesterAgent.LIGHT_CONTAINER_KEY, light.getContainerName)
        ()
      }

      override protected def shutdown(agent: Agent): Unit = {
        light.kill()
        LEAPTesterAgent.mediatorController.kill()
      }
    }
}

private[original] object LeapTester {
  val Mediated = "test/leap/LEAPTestsList.xml"
  val Direct = "io/github/kijuky/jade/original/leapDirectTestsList.xml"

  // ポートは BEManagementService のデフォルトです
  val ToMediator =
    "-port 2099 -mediator-class jade.imtp.leap.nio.NIOBEDispatcher"
  val ToMain: String = s"-port ${Test.DEFAULT_PORT}"
}

/** 分割コンテナーを、通常のコンテナーの BEManagementService につなぎます。 */
private[original] final class MediatedLeapTester
    extends LeapTester(LeapTester.Mediated, LeapTester.ToMediator)

class LeapSuite
    extends TesterSuite(classOf[MediatedLeapTester], LeapTester.Mediated)

/** 分割コンテナーを、メインコンテナーに直接つなぎます。 */
private[original] final class DirectLeapTester
    extends LeapTester(LeapTester.Direct, LeapTester.ToMain)

class LeapDirectSuite
    extends TesterSuite(classOf[DirectLeapTester], LeapTester.Direct) {
  // メインが替わると、分割コンテナーは復帰できません。新しいメインの JICPServer が、
  // プラットフォーム名の付いた再作成の要求を拒否します。取得元の JADE でも同じです
  override protected def failing: Set[String] =
    Set("BackEnd in main container fault tolerance")
}
