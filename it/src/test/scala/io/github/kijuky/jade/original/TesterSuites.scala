package io.github.kijuky.jade.original

import test.alias.AliasTesterAgent
import test.behaviours.BehavioursTesterAgent
import test.bob.BeanOntologyBuilderTesterAgent
import test.content.ContentTesterAgent
import test.content.SLOperatorsTesterAgent
import test.distribution.DistributionTesterAgent
import test.domain.JADEManagementOntologyTesterAgent
import test.domain.ams.AMSTesterAgent
import test.domain.df.DFTesterAgent
import test.domain.df.PersistentDFTesterAgent
import test.inProcess.TesterAgent as InProcessTesterAgent
import test.interPlatform.InterPlatformCommunicationTesterAgent
import test.leap.split.LeapSplitTesterAgent
import test.mainReplication.MainReplicationTesterAgent
import test.mobility.MobilityTesterAgent
import test.persDelivery.PersistentDeliveryTesterAgent
import test.proto.AchieveRETesterAgent
import test.proto.ContractNetTesterAgent
import test.proto.ProposeTesterAgent
import test.proto.SubscriptionTesterAgent
import test.proto.TwoPhTesterAgent
import test.roundTripTime.RoundTripTimeTesterAgent
import test.stress.StressTesterAgent
import test.topic.TopicTesterAgent
import test.udpmonitor.UDPMonitorTesterAgent

// 公式の testerList.xml にあるグループです。LEAP は LeapSuites にあります

class AchieveReSuite
    extends TesterSuite(
      classOf[AchieveRETesterAgent],
      "test/proto/achieveRETestsList.xml"
    )

class AliasSuite
    extends TesterSuite(
      classOf[AliasTesterAgent],
      "test/alias/aliasTestsList.xml"
    )

class AmsSuite
    extends TesterSuite(
      classOf[AMSTesterAgent],
      "test/domain/ams/amsTestsList.xml"
    )

class BeanOntologySuite
    extends TesterSuite(
      classOf[BeanOntologyBuilderTesterAgent],
      "test/bob/beanOntologyBuilderTestsList.xml"
    )

class BehavioursSuite
    extends TesterSuite(
      classOf[BehavioursTesterAgent],
      "test/behaviours/behavioursTestsList.xml"
    )

class ContentSuite
    extends TesterSuite(
      classOf[ContentTesterAgent],
      "test/content/contentTestsList.xml"
    )

class ContractNetSuite
    extends TesterSuite(
      classOf[ContractNetTesterAgent],
      "test/proto/contractNetProtoTestsList.xml"
    )

class DfSuite
    extends TesterSuite(
      classOf[DFTesterAgent],
      "test/domain/df/dfTestsList.xml"
    )

class DistributionSuite
    extends TesterSuite(
      classOf[DistributionTesterAgent],
      "test/distribution/distributionTestsList.xml"
    )

class InProcessSuite
    extends TesterSuite(
      classOf[InProcessTesterAgent],
      "test/inProcess/inProcessTestsList.xml"
    )

class InterPlatformSuite
    extends TesterSuite(
      classOf[InterPlatformCommunicationTesterAgent],
      "test/interPlatform/interPlatformTestsList.xml"
    ) {
  // US-ASCII で表せない文字が「?」に変わることを確かめるテストです。今は UTF-8 で送るので、変わらずに届きます
  override protected def failing: Set[String] =
    Set("Payload ASCII encoding")
}

class MainReplicationSuite
    extends TesterSuite(
      classOf[MainReplicationTesterAgent],
      "test/mainReplication/mainReplicationTestsList.xml"
    )

class ManagementOntologySuite
    extends TesterSuite(
      classOf[JADEManagementOntologyTesterAgent],
      "test/domain/jadeManagementOntoTestsList.xml"
    )

class MobilitySuite
    extends TesterSuite(
      classOf[MobilityTesterAgent],
      "test/mobility/mobilityTestsList.xml"
    ) {
  // examples.mobile.MobileAgent が画面を開きます
  override protected def graphical: Set[String] =
    Set("Do Move")
}

class PersistentDeliverySuite
    extends TesterSuite(
      classOf[PersistentDeliveryTesterAgent],
      "test/persDelivery/PersistentDeliveryTestsList.xml"
    )

class PersistentDfSuite
    extends TesterSuite(
      classOf[PersistentDFTesterAgent],
      "test/domain/df/persistentDFTestsList.xml"
    )

class ProposeSuite
    extends TesterSuite(
      classOf[ProposeTesterAgent],
      "test/proto/proposeTestsList.xml"
    )

class RoundTripTimeSuite
    extends TesterSuite(
      classOf[RoundTripTimeTesterAgent],
      "test/roundTripTime/roundTripTimeTestsList.xml"
    )

class SlOperatorsSuite
    extends TesterSuite(
      classOf[SLOperatorsTesterAgent],
      "test/content/SLOperatorTestsList.xml"
    )

class SplitContainerSuite
    extends TesterSuite(
      classOf[LeapSplitTesterAgent],
      "test/leap/split/LeapSplitTestsList.xml"
    ) {
  // 鍵を指定しない TLS です。JADE が使う匿名の暗号スイートを、今の JDK は無効にしています
  override protected def failing: Set[String] =
    Set("Test split-container NIO SSL", "Test split-container NIO HTTPS")
}

class StressSuite
    extends TesterSuite(
      classOf[StressTesterAgent],
      "test/stress/stressTestsList.xml"
    ) {
  // JADE は、block() と restart() が重なると、まれに restart() を失います。
  // Behaviour が 1 つのイベントのオブジェクトを使い回すためです
  override protected def unstable: Set[String] =
    Set("Deadlock on in-process interface (provided by Richard Heycock)")
}

class SubscriptionSuite
    extends TesterSuite(
      classOf[SubscriptionTesterAgent],
      "test/proto/subscriptionTestsList.xml"
    )

class TopicSuite
    extends TesterSuite(
      classOf[TopicTesterAgent],
      "test/topic/topicTestsList.xml"
    )

class TwoPhaseSuite
    extends TesterSuite(
      classOf[TwoPhTesterAgent],
      "test/proto/twoPhTestsList.xml"
    )

class UdpMonitorSuite
    extends TesterSuite(
      classOf[UDPMonitorTesterAgent],
      "test/udpmonitor/UDPMonitorTestsList.xml"
    )
