package io.github.kijuky.jade.load

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AgentId

/** 負荷をかけるプラットフォームのコンテナーです。 */
private[load] trait LoadPlatform extends AutoCloseable {

  def id(localName: String): AgentId

  /** 起動し終えると返ります。 */
  def spawn(localName: String, agent: LoadAgent): Unit

  def kill(localName: String): Unit

  /** 動いているエージェントの数です。AMS と DF も含みます。 */
  def agents: Int

  /** 動いているファイバーの数です。ファイバーを使わなければ 0 です。 */
  def fibers: Int
}

private[load] object LoadPlatform {

  /** コンテナーの役割です。 */
  enum Role {

    /** 送る側のメインコンテナーです。 */
    case Main

    /** `Main` に参加するコンテナーです。 */
    case Member

    /** `Main` と HTTP の MTP でつながる、別のプラットフォームです。 */
    case Far

    def platformName: String =
      if (this == Far) "far" else "net"
  }

  /** @param containers メインコンテナーがコンテナーを受け付けるポートです */
  final case class Ports(containers: Port, http: Port)

  def start(kind: String, role: Role, ports: Ports): LoadPlatform =
    kind match {
      case "zio"   => ZioLoad(role, ports)
      case "pekko" => PekkoLoad(role, ports)
      case "jade"  => JadeLoad(role, ports)
      case other   => sys.error(s"unknown platform $other")
    }
}
