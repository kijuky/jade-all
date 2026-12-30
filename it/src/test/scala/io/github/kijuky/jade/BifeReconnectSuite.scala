package io.github.kijuky.jade

import jade.imtp.leap.BackEndStub
import jade.imtp.leap.JICP.BIFEDispatcher
import jade.imtp.leap.JICP.Connection
import jade.imtp.leap.JICP.JICPPacket
import jade.util.leap.Properties

import java.io.IOException
import java.lang.reflect.Field
import scala.util.Try

/** 分割コンテナーの FrontEnd が、接続し直した直後の送信です。 */
class BifeReconnectSuite extends munit.FunSuite {

  private def field(name: String): Field = {
    val field = classOf[BIFEDispatcher].getDeclaredField(name)
    field.setAccessible(true)
    field
  }

  private val connection: Connection =
    new Connection {
      override def writePacket(packet: JICPPacket): Int =
        throw IOException("written")
      override def readPacket(): JICPPacket = throw IOException("read")
      override def close(): Unit = ()
      override def getRemoteHost(): String = "test"
    }

  private def reconnected: BIFEDispatcher = {
    val dispatcher = BIFEDispatcher()
    field("myStub").set(dispatcher, BackEndStub(dispatcher, Properties()))
    val input =
      Class.forName("jade.imtp.leap.JICP.BIFEDispatcher$InputManager")
    val constructor = input.getDeclaredConstructor(classOf[BIFEDispatcher])
    constructor.setAccessible(true)
    field("myInputManager").set(dispatcher, constructor.newInstance(dispatcher))
    dispatcher
  }

  test("送るものが無ければ、次の送信は順番の乱れとして拒否しない") {
    val dispatcher = reconnected
    val reconnect =
      classOf[BIFEDispatcher]
        .getDeclaredMethod("handleOutReconnection", classOf[Connection])
    reconnect.setAccessible(true)

    // monitor を持ったままにして、flush のスレッドより先に次の送信をします
    val sent =
      dispatcher.synchronized {
        reconnect.invoke(dispatcher, connection)
        Thread.sleep(500)
        // 送信は失敗させます。接続し直しのスレッドは、動かさないようにします
        field("refreshingOutput").set(dispatcher, true)
        Try(dispatcher.dispatch(Array[Byte](1), false, -1))
      }

    val refused =
      sent.failed.toOption
        .exists(_.getMessage.contains("Upsetting dispatching order"))
    assert(!refused, sent)
  }
}
