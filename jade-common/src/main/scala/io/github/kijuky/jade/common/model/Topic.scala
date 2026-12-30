package io.github.kijuky.jade.common.model

/** 宛先にすると、登録したエージェント全部に届くトピックです。JADE の TopicManagementService と同じ形です。
  *
  * 名前は `.` で区切った階層にできます。`a.*` で登録すると、`a` とその下の全部が届きます。
  */
object Topic {
  private val Platform = "TOPIC_"

  def apply(name: String): AgentId =
    AgentId(s"$name@$Platform")

  def isTopic(id: AgentId): Boolean =
    id.platformName.contains(Platform)
}
