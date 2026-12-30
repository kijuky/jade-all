package io.github.kijuky.jade.pekko.cluster

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeOutput
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.annotation.tailrec
import scala.concurrent.duration.*
import scala.concurrent.duration.Duration
import scala.util.Using

/** メインコンテナーを止めるテストで使うユーティリティです。 */
trait RecoveryTools extends JadeOutput {

  override val munitTimeout: Duration = 150.seconds

  protected final class Judge {
    val got: LinkedBlockingQueue[String] = LinkedBlockingQueue[String]()

    val agent: PekkoAgent =
      PekkoAgent(_ => {
        Behaviors.receiveMessage[AclMessage](message => {
          got.put(message.content)
          Behaviors.same
        })
      })
  }

  // answer が返るまで、ask を繰り返します
  @tailrec
  protected final def until(judge: Judge, answer: String, tries: Int)(
      ask: Int => Unit
  ): Unit = {
    ask(tries)
    val reply = Option(judge.got.poll(2, TimeUnit.SECONDS))
    if (!reply.contains(answer)) {
      assert(tries > 0, s"no answer: $reply")
      // 相手が戻る前は、届けられないという返事がすぐに来るので、少し待ちます
      TimeUnit.SECONDS.sleep(1)
      until(judge, answer, tries - 1)(ask)
    }
  }

  // judge の居る Pekko のコンテナーを参加させて、body の後で閉じます
  protected def withMember(port: Port, judge: Judge)(
      body: PekkoPlatform => Unit
  ): Unit = {
    val member =
      ContainerTools.joinWhenReady(
        port,
        Security.none,
        "pekko-echo",
        ContainerTools.echo
      )
    Using.resource(member)(_ => {
      ContainerTools.await(member.spawn(LocalName("judge"), judge.agent))
      body(member)
    })
  }

  // withMember のうえで、JADE のエージェントが答えるのを確かめてから、body を呼びます
  protected def withGreetingMember(port: Port)(
      body: (PekkoPlatform, Judge) => Unit
  ): Unit = {
    val judge = Judge()
    withMember(port, judge)(member => {
      until(judge, "jade:hello", 20)(greet(member, judge))
      body(member, judge)
    })
  }

  protected def greetAfterTakeover(
      platform: PekkoPlatform,
      judge: Judge
  ): Unit = {
    judge.got.clear()
    until(judge, "jade:hello", 20)(n => greet(platform, judge)(100 + n))
  }

  protected def greet(platform: PekkoPlatform, judge: Judge)(n: Int): Unit = {
    val asker =
      PekkoAgent(context => {
        val to = platform.agentId(LocalName("jade-echo"))
        context.send(AclMessage(Performative.Request, Seq(to), "hello"))
        Behaviors.receiveMessage[AclMessage](message => {
          judge.got.put(message.content)
          Behaviors.stopped
        })
      })
    ContainerTools.await(platform.spawn(LocalName(s"asker$n"), asker))
    ()
  }
}
