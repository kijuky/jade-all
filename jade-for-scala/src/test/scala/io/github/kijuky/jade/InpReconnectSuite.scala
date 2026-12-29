package io.github.kijuky.jade

import jade.imtp.leap.Dispatcher
import jade.imtp.leap.FrontEndStub
import jade.imtp.leap.JICP.JICPMediator
import jade.imtp.leap.JICP.JICPPacket
import jade.imtp.leap.JICP.JICPProtocol
import jade.lang.acl.ACLMessage

import java.net.InetAddress
import java.util.concurrent.LinkedBlockingQueue
import java.util.logging.Level
import java.util.logging.Logger
import scala.concurrent.Await
import scala.concurrent.ExecutionContext.Implicits.*
import scala.concurrent.Future
import scala.concurrent.blocking
import scala.concurrent.duration.*

/** メインコンテナーに参加しない BackEnd です。 */
class BackEnd(mediator: JICPMediator, stub: FrontEndStub) {

  /** FrontEnd の新しい INP をつなぎます。 */
  def connect(): InpConnection = {
    val connection = InpConnection()
    val packet =
      JICPPacket(
        JICPProtocol.CONNECT_MEDIATOR_TYPE,
        JICPProtocol.DEFAULT_INFO,
        Array[Byte](1)
      )
    val connected =
      Future(
        blocking(
          mediator.handleIncomingConnection(
            connection,
            packet,
            InetAddress.getLoopbackAddress,
            0
          )
        )
      )
    Await.result(connected, 10.seconds)
    connection
  }

  /** エージェントにメッセージを送ります。返事が来るか、後で配ることになると終わります。 */
  def send(content: String): Future[Unit] = {
    val message = ACLMessage(ACLMessage.INFORM)
    message.setContent(content)
    Future(blocking(stub.messageIn(message, "native")))
  }
}

/** 分割コンテナーの FrontEnd が、前の INP を閉じずに再接続したときの、BackEnd からの配送です。 */
abstract class InpReconnectSuite extends munit.FunSuite {

  protected def newBackEnd(newStub: Dispatcher => FrontEndStub): BackEnd

  private def newBackEnd(): BackEnd = {
    val newStub: Dispatcher => FrontEndStub = FrontEndStub(_)
    newBackEnd(newStub)
  }

  override def beforeAll(): Unit = {
    // 接続が切れたことをログに出すので、テストの間は止めます
    Logger.getLogger("").setLevel(Level.OFF)
  }

  test("返事を待っているコマンドがあっても、新しい INP がつながる") {
    val backEnd = newBackEnd()
    val first = backEnd.connect()
    backEnd.send("message-1")
    assertEquals(first.received(), Some((0, "message-1")))

    val second = backEnd.connect()
    assertEquals(second.received(), Some((0, "message-1")))
    second.answer(0)
    backEnd.send("message-2")
    assertEquals(second.received(), Some((1, "message-2")))
  }

  test("ためたコマンドを配り直している途中でも、新しい INP に続きを同じ順で配る") {
    val backEnd = newBackEnd()
    Await.result(backEnd.send("message-1"), 10.seconds)
    Await.result(backEnd.send("message-2"), 10.seconds)
    val first = backEnd.connect()
    assertEquals(first.received(), Some((0, "message-1")))
    first.answer(0)
    assertEquals(first.received(), Some((1, "message-2")))

    val second = backEnd.connect()
    assertEquals(second.received(), Some((1, "message-2")))
    second.answer(1)
    backEnd.send("message-3")
    assertEquals(second.received(), Some((2, "message-3")))
  }

  test("配り直しの途中で再接続しても、残りを同じ番号と順で配る") {
    val backEnd = newBackEnd()
    Await.result(backEnd.send("message-1"), 10.seconds)
    Await.result(backEnd.send("message-2"), 10.seconds)
    Await.result(backEnd.send("message-3"), 10.seconds)
    val first = backEnd.connect()
    assertEquals(first.received(), Some((0, "message-1")))

    val second = backEnd.connect()
    assertEquals(second.received(), Some((0, "message-1")))
    second.answer(0)
    assertEquals(second.received(), Some((1, "message-2")))
    second.answer(1)
    assertEquals(second.received(), Some((2, "message-3")))
  }

  test("配るものが無ければ、つないだ後のコマンドをすぐに配る") {
    val backEnd = newBackEnd()
    backEnd.connect()
    val second = backEnd.connect()
    backEnd.send("message-1")
    assertEquals(second.received(), Some((0, "message-1")))
  }

  test("前の再接続の配り直しが終わっても、新しい INP の配り直しの前には配らない") {
    val finished = LinkedBlockingQueue[Runnable]()
    val backEnd =
      newBackEnd(dispatcher => {
        new FrontEndStub(dispatcher) {
          override def flushOnReconnection(nothingToFlush: Runnable): Unit =
            finished.put(nothingToFlush)
        }
      })
    backEnd.connect()
    backEnd.connect()

    // 配ると、返事が来ないので終わりません
    finished.take().run()
    Await.result(backEnd.send("message-1"), 10.seconds)
  }
}
