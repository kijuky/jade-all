package io.github.kijuky.jade

import jade.imtp.leap.Dispatcher
import jade.imtp.leap.FrontEndStub
import jade.imtp.leap.ICPDispatchException
import jade.imtp.leap.ICPException
import jade.lang.acl.ACLMessage

import java.nio.charset.StandardCharsets
import java.util.concurrent.CountDownLatch
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import java.util.logging.Level
import java.util.logging.Logger
import scala.concurrent.Await
import scala.concurrent.ExecutionContext.Implicits.*
import scala.concurrent.Future
import scala.concurrent.blocking
import scala.concurrent.duration.*

/** 接続が切れている間にためたコマンドの、配り直しです。 */
class PostponedCommandSuite extends munit.FunSuite {

  /** 配り直しで渡された、前に送ったときの番号とメッセージの内容です。 */
  private class Flushed {
    private val commands = LinkedBlockingQueue[(Int, String)]()

    def put(oldSessionId: Int, content: String): Unit =
      commands.put((oldSessionId, content))

    def next(): Option[(Int, String)] =
      Option(commands.poll(10, TimeUnit.SECONDS))
  }

  private def content(command: Array[Byte]): String = {
    val data = String(command, StandardCharsets.ISO_8859_1)
    "message-[0-9]+".r.findFirstIn(data).getOrElse(data)
  }

  private def send(stub: FrontEndStub, content: String): Unit = {
    val message = ACLMessage(ACLMessage.INFORM)
    message.setContent(content)
    stub.messageIn(message, "native")
  }

  override def beforeAll(): Unit = {
    // 送れなかったことをログに出すので、テストの間は止めます
    Logger.getLogger("").setLevel(Level.OFF)
  }

  test("配り直しの途中で切れたコマンドは、次も同じ番号で送る") {
    val flushed = Flushed()
    // 配り直しは、番号 2 で送った後に切れたことにします。それ以外は、つながっていないことにします
    val dispatcher: Dispatcher =
      (command, flush, oldSessionId) => {
        if (!flush) throw ICPException("unreachable")
        flushed.put(oldSessionId, content(command))
        throw ICPDispatchException("cut", 2)
      }
    val stub = FrontEndStub(dispatcher)

    send(stub, "message-1")
    stub.flush()
    assertEquals(flushed.next(), Some((-1, "message-1")))
    // 配り直しをしている間は、終わるまで待ちます
    send(stub, "message-2")
    stub.flush()
    assertEquals(flushed.next(), Some((2, "message-1")))
  }

  test("送った後に切れたコマンドは、つながらずに拒否されたものより先に配り直す") {
    val flushed = Flushed()
    val sent = CountDownLatch(1)
    val refused = CountDownLatch(1)
    // message-1 は、番号 2 で送り、message-2 が拒否された後に切れたことにします
    val dispatcher: Dispatcher =
      (command, flush, oldSessionId) => {
        if (flush) flushed.put(oldSessionId, content(command))
        else if (content(command) == "message-1") {
          sent.countDown()
          refused.await()
          throw ICPDispatchException("cut", 2)
        }
        throw ICPException("unreachable")
      }
    val stub = FrontEndStub(dispatcher)

    val first = Future(blocking(send(stub, "message-1")))
    sent.await()
    send(stub, "message-2")
    refused.countDown()
    Await.result(first, 10.seconds)
    stub.flush()
    assertEquals(flushed.next(), Some((2, "message-1")))
  }
}
