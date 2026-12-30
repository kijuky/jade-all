package io.github.kijuky.jade.iiop.common

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.iiop.common.wire.FIPA.MTSHelper
import org.omg.CORBA.ORB

import java.time.Instant
import java.util.Locale
import java.util.Properties

/** FIPA の IIOP 転送（SC00075）でメッセージを送受信する、GlassFish の ORB です。
  *
  * どのメソッドも、終わるまで呼び出し元のスレッドを止めます。待ってよいスレッドで呼んでください。
  *
  * @param address 相手に通知するアドレス（IOR）です
  */
private[jade] final class IiopOrb private (
    orb: ORB,
    marshalling: Marshalling,
    val address: TransportAddress
) {

  /** `target` に送ります。届かなければ、例外を投げます。 */
  def send(
      target: TransportAddress,
      to: AgentId,
      message: AclMessage,
      at: Instant
  ): Unit = {
    val servant = MTSHelper.narrow(orb.string_to_object(target))
    servant.message(marshalling.write(to, message, at))
    // message は返事の無い操作なので、続けて相手の有無を尋ね、その返事で届いたことを確かめます
    require(!servant._non_existent(), "no such object")
  }

  def close(): Unit = {
    orb.shutdown(false)
    orb.destroy()
  }
}

private[jade] object IiopOrb {

  /** IIOP で送れるアドレスかどうかです。 */
  def handles(address: TransportAddress): Boolean = {
    val lower = address.toLowerCase(Locale.ROOT)
    lower.startsWith("ior:") || lower.startsWith("corbaloc:")
  }

  /** `at` で受け付けを始めます。
    *
    * @param inbound 届いたメッセージと、その宛先を渡します
    * @param warn 受け付けられなかった理由を渡します
    */
  def open(
      at: Endpoint,
      inbound: (AclMessage, Seq[AgentId]) => Unit,
      warn: String => Unit
  ): IiopOrb = {
    val orb = start(at)
    val marshalling = Marshalling(orb)
    val servant = FipaServant(marshalling, inbound, warn)
    orb.connect(servant)
    IiopOrb(orb, marshalling, TransportAddress(orb.object_to_string(servant)))
  }

  private def start(at: Endpoint): ORB = {
    // 指定が無いと、新しい JDK では ORB が起動できません
    val gmbal = "org.glassfish.gmbal.no.multipleUpperBoundsException"
    System.getProperties.putIfAbsent(gmbal, "true")
    val properties = Properties()
    properties.setProperty("com.sun.corba.ee.ORBServerHost", at.host.value)
    properties.setProperty(
      "com.sun.corba.ee.ORBServerPort",
      at.port.number.toString
    )
    // 応答の無い相手を、待ち続けないようにします
    properties.setProperty(
      "com.sun.corba.ee.transport.ORBWaitForResponseTimeout",
      "30000"
    )
    ORB.init(Array.empty[String], properties)
  }
}
