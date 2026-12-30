package io.github.kijuky.jade.common.jicp.frontend

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName

import scala.concurrent.Future

/** 分割コンテナーとしてメインコンテナーに参加した、実行環境のコンテナーです。jade-on-pekko や jade-on-zio が作って渡します。 */
private[jade] trait SplitMember {

  def platformName: String

  /** HTTP の MTP のアドレスです。 */
  def address: String

  /** FrontEnd のエージェントが、自分で中断か再開をしました。 */
  def stateChanged(localName: LocalName, suspended: Boolean): Future[Unit]

  /** 閉じ始めます。閉じ終えるのは待ちません。 */
  def close(): Unit

  /** FrontEnd のエージェントの代わりを起動します。
    *
    * @param received 代わりのエージェントに届いたメッセージを受け取ります
    * @param killed 代わりのエージェントが、[[SplitMember.Proxy.stop]] でなく、AMS などに止められたときに呼びます
    */
  def spawnProxy(
      name: LocalName,
      received: AclMessage => Unit,
      killed: () => Unit
  ): Future[SplitMember.Proxy]
}

private[jade] object SplitMember {

  /** 起動した代わりのエージェントです。 */
  trait Proxy {

    /** 代わりのエージェントを送信者にして送ります。 */
    def send(message: AclMessage): Unit

    /** トピックに登録するか、登録をやめます。 */
    def subscribe(topic: AgentId, registered: Boolean): Future[Unit]

    def stop(): Unit
  }
}
