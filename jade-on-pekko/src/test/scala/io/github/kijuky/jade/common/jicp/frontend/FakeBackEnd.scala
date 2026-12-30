package io.github.kijuky.jade.common.jicp.frontend

import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.Future

/** 閉じられたかを覚えるだけの BackEnd です。 */
final class FakeBackEnd extends BackEnd {
  val closed: AtomicBoolean = AtomicBoolean()

  override def properties: Seq[(String, String)] = Nil

  override def resynchronising(): Unit = ()

  override def resynchronised(): Unit = ()

  override def handle(command: FrontCommand): Future[FrontCommand] =
    Future.successful(command)

  override def close(): Unit = closed.set(true)
}
