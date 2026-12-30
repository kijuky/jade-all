package io.github.kijuky.jade.pekko.assembly

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.ams.Origins
import io.github.kijuky.jade.common.ams.observation.Introspection
import io.github.kijuky.jade.common.concurrent.Gate
import io.github.kijuky.jade.common.local.AgentControl
import io.github.kijuky.jade.common.local.IntraPlatform
import io.github.kijuky.jade.common.local.LocalAgents
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.security.Guard
import io.github.kijuky.jade.pekko.PekkoAgentProvider
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.http.HttpTransport
import io.github.kijuky.jade.pekko.local.Guardian
import io.github.kijuky.jade.pekko.local.LocalControl
import io.github.kijuky.jade.pekko.local.LocalDirectory
import io.github.kijuky.jade.pekko.mtp.Mtps
import org.apache.pekko.actor.typed.ActorRef

import java.time.Clock
import scala.collection.concurrent.TrieMap
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.Promise

/** コンテナーの通信と actor の仕組みを、配線します。 */
private[pekko] object PlatformWiring {

  /** プラットフォームの名前と、ほかのコンテナーとの通信を作ります。 */
  type Connect =
    (LocalAgents, Scope) => Future[(String, Option[IntraPlatform])]

  def create(
      scopes: Scopes,
      connect: Connect,
      at: Endpoint,
      security: Security,
      control: AgentControl => AgentControl,
      guard: Option[Guard]
  )(using clock: Clock): Future[PekkoPlatform] = {
    val agents = TrieMap.empty[String, ActorRef[AclMessage]]
    // エージェントが起動するのはできあがった後なので、止まったことの通知は必ず届きます
    val ready = Promise[PekkoPlatform]()
    // できあがる前に届いたものは、できあがってから、届いた順に扱います
    val whenReady = Gate(ready.future)
    given scope: Scope = scopes.open("jade-on-pekko")
    val system = scope.system
    val guardian =
      scope.spawn(
        Guardian(
          agents,
          localName => {
            whenReady.pass(_.started(LocalName(localName)))
          },
          localName => {
            whenReady.pass(_.stopped(LocalName(localName)))
          }
        ),
        "agents"
      )
    given ExecutionContext = system.executionContext
    val controlled = Promise[AgentControl]()
    // イベントは、できあがる前にも起きるので、順番を保って後から渡します
    val watching = Promise[Introspection]()
    val whenWatching = Gate(watching.future)
    val loader = system.dynamicAccess.classLoader
    val origins =
      Origins(className => PekkoAgentProvider.find(className, loader).nonEmpty)
    val local =
      LocalDirectory(
        agents,
        system,
        (message, receiver, reason) => {
          whenReady.pass(_.bounce(message, receiver, reason))
        },
        controlled.future,
        (message, receiver) => {
          whenReady.pass(_.router.forward(message, receiver))
        },
        ready.future.map(_.address),
        event => {
          origins.observe(event)
          whenWatching.pass(_.publish(event))
        }
      )
    // 外から届くメッセージも、エージェントが送るものと同じ経路で配ります
    // このプラットフォームのエージェントは MTP を通らないので、そう名乗る送信者は偽りです。
    // 配ると、その名前の所有者の権限で AMS が操作します
    val inbound: (AclMessage, Seq[AgentId]) => Unit =
      (message, to) => {
        whenReady.pass(platform => {
          message.sender
            .filter(_.claims(platform.name))
            .fold({
              val (here, elsewhere) = to.partition(_.claims(platform.name))
              elsewhere.foreach(other => {
                local.warn(s"dropped a message for ${other.name}")
              })
              here.foreach(platform.router.deliver(message, _))
            })(sender => {
              local.warn(s"rejected a message from outside as ${sender.name}")
            })
        })
      }
    val connecting = connect(local, scope)
    val platform =
      for {
        connected <- connecting
        http <-
          HttpTransport.bind(at, inbound, local.warn, security)
      } yield {
        val (name, intra) = connected
        val introspection =
          Introspection(
            PlatformName(name),
            at.host,
            message => {
              whenReady.pass(_.router.route(message))
            }
          )
        introspection.publish(
          PlatformEvent.MtpAdded(http.address, ContainerName.Main)
        )
        watching.success(introspection)
        PekkoPlatform(
          PlatformName(name),
          scope,
          guardian,
          agents,
          local,
          intra,
          http,
          Mtps(inbound, local.warn),
          introspection,
          origins,
          guard
        )
      }
    ready.completeWith(platform)
    controlled.completeWith(
      platform.map(made => control(LocalControl(made, local, system, guardian)))
    )
    // 失敗したら、起動したものを残しません
    // 自分で作った ActorSystem の dispatcher は止めると使えないので、その場で続けます
    platform.recoverWith(error => {
      // 接続できていれば、閉じ終えるのを待ってからクリーンアップします。そうしないと、エンドポイントが残ったまま失敗を返します
      connecting
        .flatMap { case (_, intra) =>
          intra.fold(Future.unit)(
            _.close().map(_ => ())(using
              ExecutionContext.parasitic
            )
          )
        }(using ExecutionContext.parasitic)
        .transformWith(_ => {
          scope.close()
          scope.whenClosed.flatMap(_ => Future.failed(error))(using
            ExecutionContext.parasitic
          )
        })(using ExecutionContext.parasitic)
    })(using ExecutionContext.parasitic)
  }
}
