package io.github.kijuky.jade.wasm

import io.github.kijuky.jade.wasm.common.AgentCode
import io.github.kijuky.jade.wasm.common.WasmHost
import jade.core.MessageQueue
import jade.lang.acl.ACLMessage
import jade.lang.acl.MessageTemplate
import jade.util.leap.List as LeapList

import java.util.LinkedList
import java.util.List as JavaList
import java.util.concurrent.atomic.AtomicInteger
import scala.jdk.CollectionConverters.*

/** メインコンテナーがロケーションを書き換え、移動先に動かし始めるように頼む前に、`committed` を呼ぶエージェントです。
  *
  * JADE は、ちょうどそのときに、残っているメッセージをキューから写します。
  */
private final class CommittingAgent(
    host: WasmHost,
    code: AgentCode,
    committed: () => Unit
) extends WasmAgent(host, code) {
  override protected def createMessageQueue(): MessageQueue =
    CommittedQueue(committed)
}

private final class CommittedQueue(committed: () => Unit) extends MessageQueue {
  private val messages = LinkedList[ACLMessage]()
  private val limit = AtomicInteger()

  override def addFirst(message: ACLMessage): Unit = {
    messages.addFirst(message)
  }

  override def addLast(message: ACLMessage): Unit = {
    messages.addLast(message)
  }

  override def getMaxSize: Int = limit.get()

  override def setMaxSize(size: Int): Unit = {
    limit.set(size)
  }

  override def isEmpty: Boolean = messages.isEmpty

  override def size: Int = messages.size

  override def receive(template: MessageTemplate): ACLMessage =
    receive(template, 1).asScala.headOption.orNull

  override def receive(
      template: MessageTemplate,
      most: Int
  ): JavaList[ACLMessage] = {
    val found =
      messages.asScala
        .filter(message => Option(template).forall(_.`match`(message)))
        .take(most)
        .toSeq
    messages.removeAll(found.asJava)
    found.asJava
  }

  override def copyTo(list: LeapList): Unit = {
    committed()
    messages.forEach(message => {
      list.add(message)
    })
  }
}
