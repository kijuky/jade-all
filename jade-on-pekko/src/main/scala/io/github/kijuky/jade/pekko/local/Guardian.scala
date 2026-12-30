package io.github.kijuky.jade.pekko.local

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.LocalName
import org.apache.pekko.actor.typed.ActorRef
import org.apache.pekko.actor.typed.Behavior
import org.apache.pekko.actor.typed.SupervisorStrategy
import org.apache.pekko.actor.typed.Terminated
import org.apache.pekko.actor.typed.scaladsl.ActorContext
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import scala.collection.concurrent.TrieMap

/** エージェントの actor を起動し、止まったものをレジストリから外します。 */
private[pekko] object Guardian {
  sealed trait Request

  final case class Spawn(
      name: LocalName,
      behavior: Behavior[AclMessage],
      replyTo: ActorRef[Boolean]
  ) extends Request

  /** 外から止めます。居たかどうかを返します。 */
  final case class Stop(name: LocalName, replyTo: ActorRef[Boolean])
      extends Request

  def apply(
      agents: TrieMap[String, ActorRef[AclMessage]],
      started: String => Unit,
      stopped: String => Unit
  ): Behavior[Request] = {
    // 止め終わるのを待っている相手は、エージェントの名前の鍵で覚えます
    def serve(
        stopping: Map[String, Seq[ActorRef[Boolean]]]
    ): Behavior[Request] =
      Behaviors
        .receive[Request]((context, request) => {
          request match {
            case spawn: Spawn =>
              start(context, agents, started, spawn)
              Behaviors.same
            case Stop(name, reply) =>
              val key = AgentName.key(name)
              agents
                .get(key)
                .fold({
                  reply ! false
                  Behaviors.same[Request]
                })(found => {
                  context.stop(found)
                  val waiting = stopping.getOrElse(key, Nil)
                  serve(stopping.updated(key, waiting :+ reply))
                })
          }
        })
        .receiveSignal { case (_, Terminated(agent)) =>
          val name = ActorNames.agentName(agent)
          val key = AgentName.key(name)
          agents.remove(key)
          stopped(name)
          // レジストリから外して通知した後に答えるので、同じ名前ですぐ起動できます
          stopping.getOrElse(key, Nil).foreach(_ ! true)
          serve(stopping.removed(key))
        }
    // 依頼 1 件の例外で、全部のエージェントが止まらないようにします
    Behaviors.supervise(serve(Map.empty)).onFailure(SupervisorStrategy.resume)
  }

  private def start(
      context: ActorContext[Request],
      agents: TrieMap[String, ActorRef[AclMessage]],
      started: String => Unit,
      spawn: Spawn
  ): Unit = {
    val isNew = !agents.contains(AgentName.key(spawn.name))
    if (isNew) {
      // 起動の処理で送ったメッセージへの返事が、レジストリに載る前に届かないように、actor が自分で先に載ります
      val registered =
        Behaviors.setup[AclMessage](self => {
          agents.put(AgentName.key(spawn.name), self.self)
          spawn.behavior
        })
      val agent = context.spawn(registered, ActorNames.of(spawn.name))
      context.watch(agent)
      // spawn の返事より後に送れば届くように、こちらでも載せます
      agents.put(AgentName.key(spawn.name), agent)
      // 止まったことと同じ actor から通知するので、順番は入れ替わりません
      started(spawn.name)
    }
    spawn.replyTo ! isNew
  }
}
