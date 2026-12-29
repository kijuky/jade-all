package io.github.kijuky.jade

import jade.core.Profile
import jade.core.ProfileImpl
import jade.imtp.leap.JICP.Connection
import jade.imtp.leap.JICP.JICPMediator
import jade.imtp.leap.JICP.JICPMediatorManager
import jade.imtp.leap.JICP.JICPPacket
import jade.imtp.leap.JICP.JICPPeer
import jade.imtp.leap.JICP.JICPProtocol
import jade.imtp.leap.JICP.JICPServer
import jade.util.leap.Properties

import java.net.InetAddress
import java.net.ServerSocket
import java.util.Hashtable
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import java.util.logging.Level
import java.util.logging.Logger

/** 分割コンテナーの FrontEnd が、BackEnd につなぐときの返事です。 */
class ConnectMediatorSuite extends munit.FunSuite {

  /** 接続を受け取ると、すぐに別のスレッドからコマンドを送る BackEnd です。 */
  private object EagerMediator extends JICPMediator {
    override def handleIncomingConnection(
        connection: Connection,
        packet: JICPPacket,
        address: InetAddress,
        port: Int
    ): Boolean = {
      val command =
        JICPPacket(
          JICPProtocol.COMMAND_TYPE,
          JICPProtocol.DEFAULT_INFO,
          Array[Byte](1)
        )
      val sending =
        Thread(() => {
          connection.writePacket(command)
          ()
        })
      sending.start()
      // 送り終えるのを待ちます。返事の後まで送れないなら、待つのをやめます
      sending.join(500)
      true
    }
    override def getID: String = "eager"
    override def init(
        manager: JICPMediatorManager,
        id: String,
        properties: Properties
    ): Unit = ()
    override def kill(): Unit = ()
    override def handleJICPPacket(
        packet: JICPPacket,
        address: InetAddress,
        port: Int
    ): JICPPacket = packet
    override def tick(time: Long): Unit = ()
  }

  /** FrontEnd が INP をつなぐ接続です。通信はせず、メモリーの中で受け渡します。 */
  private class FrontEndConnection extends Connection {
    private val packets = LinkedBlockingQueue[JICPPacket]()
    override def readPacket(): JICPPacket =
      JICPPacket(
        JICPProtocol.CONNECT_MEDIATOR_TYPE,
        JICPProtocol.DEFAULT_INFO,
        EagerMediator.getID,
        Array[Byte](1)
      )
    override def writePacket(packet: JICPPacket): Int = {
      packets.put(packet)
      packet.getLength
    }
    override def close(): Unit = ()
    override def getRemoteHost: String = "test"

    /** 次に届いたパケットの種類です。 */
    def received(): Option[Byte] =
      Option(packets.poll(10, TimeUnit.SECONDS)).map(_.getType)
  }

  /** 待ち受けはせず、`connection` のパケットだけを処理します。 */
  private def serve(connection: Connection): Unit = {
    val profile = ProfileImpl(true)
    profile.setParameter(Profile.LOCAL_HOST, "127.0.0.1")
    val peer =
      new JICPPeer {
        override def getServerSocket(
            host: String,
            port: Int,
            changePortIfBusy: Boolean
        ): ServerSocket = ServerSocket()
      }
    val server =
      JICPServer(profile, peer, identity(_), peer.getConnectionFactory, 1)
    val mediators = classOf[JICPServer].getDeclaredField("mediators")
    mediators.setAccessible(true)
    mediators
      .get(server)
      .asInstanceOf[Hashtable[String, JICPMediator]]
      .put(EagerMediator.getID, EagerMediator)

    val newHandler =
      Class
        .forName(s"${classOf[JICPServer].getName}$$ConnectionHandler")
        .getConstructors
        .head
    newHandler.setAccessible(true)
    val address = InetAddress.getLoopbackAddress
    newHandler.newInstance(server, connection, address, 0, 0) match {
      case handler: Thread => handler.start()
    }
  }

  override def beforeAll(): Unit = {
    // 接続をログに出すので、テストの間は止めます
    Logger.getLogger("").setLevel(Level.OFF)
  }

  test("BackEnd がすぐにコマンドを送っても、つないだ返事が先に届く") {
    val connection = FrontEndConnection()
    serve(connection)
    assertEquals(connection.received(), Some(JICPProtocol.RESPONSE_TYPE))
    assertEquals(connection.received(), Some(JICPProtocol.COMMAND_TYPE))
  }
}
