package io.github.kijuky.jade.common.jicp.frontend

import io.github.kijuky.jade.common.local.AgentControl
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.LocalName

import scala.collection.mutable
import scala.concurrent.Await
import scala.concurrent.Future
import scala.concurrent.Promise
import scala.concurrent.duration.*

class SplitControlSuite extends munit.FunSuite {
  private val name = LocalName("agent")

  private object Control extends AgentControl {
    def kill(localName: LocalName): Future[Boolean] = Future.successful(true)
    def suspend(localName: LocalName): Future[Boolean] = Future.successful(true)
    def resume(localName: LocalName): Future[Boolean] = Future.successful(true)
    def shutdown(): Unit = ()
    def create(
        localName: LocalName,
        className: ClassName,
        arguments: Seq[String]
    ): Future[Unit] = Future.unit
  }

  private object Member extends SplitMember {
    def platformName: String = "net"
    def address: String = ""
    def close(): Unit = ()
    def stateChanged(localName: LocalName, suspended: Boolean): Future[Unit] =
      Future.unit
    def spawnProxy(
        name: LocalName,
        received: AclMessage => Unit,
        killed: () => Unit
    ): Future[SplitMember.Proxy] = Future.never
  }

  // 参加してから、最初のエージェントの代わりがそろうまでに、AMS から依頼が来ることがあります
  test("コンテナーができあがる前の中断と再開も、来た順に FrontEnd に回す") {
    val sent = mutable.Buffer.empty[FrontCode]
    val made = Promise[SplitContainer]()
    val control = SplitContainer.forwardTo(made.future)(Control)
    control.suspend(name)
    control.resume(name)
    made.success(
      Await.result(
        SplitContainer.welcome(Member, Map.empty, sent += _.code),
        10.seconds
      )
    )
    assertEquals(
      sent.toSeq,
      Seq(FrontCode.SuspendAgent, FrontCode.ResumeAgent)
    )
  }
}
