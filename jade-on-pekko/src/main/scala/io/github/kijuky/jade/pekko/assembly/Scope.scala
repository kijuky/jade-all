package io.github.kijuky.jade.pekko.assembly

import io.github.kijuky.jade.common.runtime.Engine
import org.apache.pekko.actor.typed.ActorRef
import org.apache.pekko.actor.typed.ActorSystem
import org.apache.pekko.actor.typed.Behavior
import org.apache.pekko.actor.typed.Props
import org.apache.pekko.actor.typed.Terminated
import org.apache.pekko.actor.typed.scaladsl.Behaviors
import org.apache.pekko.actor.typed.scaladsl.adapter.*
import org.apache.pekko.stream.Materializer

import java.util.UUID
import java.util.concurrent.ConcurrentLinkedQueue
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.Promise
import scala.jdk.CollectionConverters.*

/** 1 つのプラットフォームが `ActorSystem` の上で使うものです。閉じると、まとめてクリーンアップします。
  *
  * stream は [[materializer]] で、actor は [[spawn]] で起動してください。外から渡された `ActorSystem` は
  * 止めないので、そうでないと閉じた後に残ります。
  *
  * @param owned 自分で作った `ActorSystem` なら、閉じるときに止めます
  */
private[pekko] final class Scope(val system: ActorSystem[?], owned: Boolean) {
  val materializer: Materializer = Materializer(system)

  /** jade-common の処理を、この `ActorSystem` で動かします。 */
  given engine: Engine = PekkoEngine(system)

  private val actors = ConcurrentLinkedQueue[ActorRef[Nothing]]()

  private val closed = Promise[Unit]()

  // 外の ActorSystem が先に止まった場合も、閉じたことになります
  closed.completeWith(
    system.whenTerminated.map(_ => ())(using ExecutionContext.parasitic)
  )

  val whenClosed: Future[Unit] = closed.future

  def spawn[A](behavior: Behavior[A], name: String): ActorRef[A] = {
    // 同じ ActorSystem で何度起動しても、名前がぶつからないようにします
    val unique = s"jade-$name-${UUID.randomUUID()}"
    val actor = system.systemActorOf(behavior, unique, Props.empty)
    actors.add(actor)
    actor
  }

  def close(): Unit = {
    materializer.shutdown()
    if (owned) system.terminate()
    else {
      // 止まり終えるのを待ってから、閉じたことにします
      val stopping = Scope.stopping(actors.asScala.toSeq, closed)
      try {
        system.systemActorOf(
          stopping,
          s"jade-stop-${UUID.randomUUID()}",
          Props.empty
        )
        ()
      } catch {
        // 終了を始めた ActorSystem には actor を作れません。終了すれば、閉じたことになります
        case _: IllegalStateException => ()
      }
    }
  }
}

private[pekko] object Scope {

  private def stopping(
      actors: Seq[ActorRef[Nothing]],
      done: Promise[Unit]
  ): Behavior[Nothing] = {
    def waiting(left: Int): Behavior[Nothing] =
      if (left == 0) {
        done.trySuccess(())
        Behaviors.stopped
      } else {
        Behaviors.receiveSignal[Nothing] { case (_, Terminated(_)) =>
          waiting(left - 1)
        }
      }
    Behaviors.setup[Nothing](context => {
      actors.foreach(actor => {
        context.watch(actor)
        context.system.classicSystem.stop(actor.toClassic)
      })
      waiting(actors.size)
    })
  }
}
