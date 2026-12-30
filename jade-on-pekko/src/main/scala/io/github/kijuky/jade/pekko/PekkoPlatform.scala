package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.ams.AgentPlacement
import io.github.kijuky.jade.common.ams.JadeManagement
import io.github.kijuky.jade.common.ams.Origins
import io.github.kijuky.jade.common.ams.observation.Introspection
import io.github.kijuky.jade.common.local.IntraPlatform
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.local.PlatformKeys
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.security.Guard
import io.github.kijuky.jade.common.security.crypto.Algorithms
import io.github.kijuky.jade.pekko.assembly.Scope
import io.github.kijuky.jade.pekko.assembly.Scopes
import io.github.kijuky.jade.pekko.delivery.Router
import io.github.kijuky.jade.pekko.http.HttpTransport
import io.github.kijuky.jade.pekko.local.ActorNames
import io.github.kijuky.jade.pekko.local.Guardian
import io.github.kijuky.jade.pekko.local.LocalDirectory
import io.github.kijuky.jade.pekko.local.ResidentAgents
import io.github.kijuky.jade.pekko.mtp.MtpProvider
import io.github.kijuky.jade.pekko.mtp.Mtps
import org.apache.pekko.Done
import org.apache.pekko.actor.ClassicActorSystemProvider
import org.apache.pekko.actor.CoordinatedShutdown
import org.apache.pekko.actor.typed.ActorRef
import org.apache.pekko.actor.typed.DispatcherSelector

import java.net.URI
import java.nio.file.Path
import java.security.PublicKey
import java.util.UUID
import java.util.concurrent.atomic.AtomicBoolean
import scala.collection.concurrent.TrieMap
import scala.concurrent.Await
import scala.concurrent.Future
import scala.concurrent.duration.*

/** Pekko の上で動く、FIPA のプラットフォームのコンテナーです。
  *
  * 作り方は 3 つあります。[[PekkoPlatform.start]] は 1 つのコンテナーで、[[PekkoPlatform.main]] は
  * JADE のコンテナーが参加できるメインコンテナー、[[PekkoPlatform.join]] は JADE のネットワークに参加するコンテナーです。
  */
final class PekkoPlatform private[pekko] (
    val name: PlatformName,
    scope: Scope,
    guardian: ActorRef[Guardian.Request],
    agents: TrieMap[String, ActorRef[AclMessage]],
    local: LocalDirectory,
    private[pekko] val intra: Option[IntraPlatform],
    http: HttpTransport,
    mtps: Mtps,
    private[pekko] val introspection: Introspection,
    private val origins: Origins,
    private val guard: Option[Guard]
) extends AutoCloseable {
  private val system = scope.system

  private[pekko] val router = Router(name, local, intra, http, mtps)

  // AMS の管理の操作が使います
  private[pekko] def management: JadeManagement =
    JadeManagement(
      AgentPlacement(
        name,
        Host(URI(address).getHost),
        () => agentNames,
        intra.flatMap(_.admin)
      )(using system.executionContext),
      local.control,
      introspection,
      origins,
      guard
    )(using system.executionContext)

  /** ほかのプラットフォームがメッセージを送ってくる URL です。 */
  val address: TransportAddress = http.address

  /** JADE のコンテナーと通信するポートです。1 つのコンテナーだけのプラットフォームにはありません。 */
  val containerPort: Option[Port] = intra.map(_.port)

  /** このコンテナーの名前です。create-agent などで指定します。 */
  val containerName: Option[ContainerName] = intra.map(_.name)

  /** HTTP のほかの MTP を足します。IIOP は `jade-on-pekko-iiop` にあります。
    *
    * @return 足した MTP のアドレス。相手に通知する [[io.github.kijuky.jade.common.model.AgentId]] のアドレスに使います
    */
  def install(provider: MtpProvider): Future[TransportAddress] =
    mtps
      .install(provider)
      .map(address => {
        intra.foreach(_.mtpInstalled(address))
        local.publish(PlatformEvent.MtpAdded(address, ContainerName.Main))
        address
      })(using system.executionContext)

  /** メインコンテナーの障害からの復旧に備えます。
    *
    * 参加しているコンテナーを `file` に残します。前に残したコンテナーがあれば、呼び戻します。
    * 呼び戻すには、前と同じ名前とポートで起動してください。JADE のコンテナーは、FaultRecoveryService を指定して起動してあるものが、エージェントも通知し直します。
    */
  def persist(file: Path): Future[Unit] =
    intra.fold(
      Future.failed[Unit](
        UnsupportedOperationException("only a main container can persist")
      )
    )(_.persist(file))

  def agentId(localName: LocalName): AgentId =
    AgentId(s"$localName@$name", Seq(address))

  private val keys =
    PlatformKeys(name, local.keyring, () => local.residents, intra)(using
      system.executionContext
    )

  private val residents =
    ResidentAgents(
      system,
      guardian,
      agents,
      local,
      router,
      intra,
      keys,
      agentId
    )

  /** 定義からエージェントを起動します。このプラットフォームに同じ名前のエージェントがあれば失敗します。 */
  def spawn(localName: LocalName, agent: PekkoAgent): Future[AgentId] =
    residents.spawn(localName, agent)

  /** 署名と暗号化を使えるようにします。JADE-S の SignatureService と EncryptionService にあたります。
    *
    * このコンテナーのエージェントの鍵の組を作ります。メインコンテナーで済ませてから、参加しているコンテナーで呼びます。
    */
  def useKeys(algorithms: Algorithms): Future[Unit] =
    keys.use(algorithms)

  /** エージェントの公開鍵です。ほかのプラットフォームの相手に渡して、[[trust]] してもらいます。 */
  def publicKey(localName: LocalName): Option[PublicKey] =
    keys.publicKey(localName)

  /** ほかのプラットフォームのエージェントの公開鍵を登録します。JADE-S の `addTrustedPrincipal` にあたります。 */
  def trust(agent: AgentId, key: PublicKey): Unit =
    keys.trust(agent, key)

  private val closing = AtomicBoolean()

  /** このコンテナーの中で起きた中断と再開を反映して、メインコンテナーに通知します。 */
  private[pekko] def stateChanged(
      localName: LocalName,
      suspended: Boolean
  ): Future[Unit] =
    residents.stateChanged(localName, suspended)

  /** 閉じ終えると完了します。別のコンテナーから kill-container で閉じられた場合も分かります。 */
  val whenClosed: Future[Unit] = scope.whenClosed

  // 外の ActorSystem が終了するときは、その前にこのプラットフォームを閉じます
  private val shutdown =
    CoordinatedShutdown(system).addCancellableTask(
      CoordinatedShutdown.PhaseBeforeServiceUnbind,
      s"close-jade-$name-${UUID.randomUUID()}"
    )(() => {
      Future {
        close()
        Done
      }(using system.dispatchers.lookup(DispatcherSelector.blocking()))
    })

  /** 何度呼んでもかまいません。外から渡された `ActorSystem` は、止めません。 */
  override def close(): Unit = {
    if (closing.compareAndSet(false, true)) {
      shutdown.cancel()
      // 通信を閉じ終えてから、actor を止めます
      Await.ready(http.close(), 30.seconds)
      Await.ready(mtps.close(), 30.seconds)
      intra.foreach(other => Await.ready(other.close(), 30.seconds))
      scope.close()
    }
    Await.ready(whenClosed, 30.seconds)
  }

  private[pekko] def agentNames: Future[Seq[LocalName]] =
    intra.fold(
      Future.successful(
        agents.values.map(ActorNames.agentName).toSeq
      )
    )(
      _.agentNames
    )

  private[pekko] def bounce(
      message: AclMessage,
      receiver: AgentId,
      reason: String
  ): Unit =
    router.bounce(message, agentId(LocalName(AgentName.Ams)), receiver, reason)

  private[pekko] def started(localName: LocalName): Unit =
    introspection.publish(
      PlatformEvent.AgentBorn(localName, ContainerName.Main)
    )

  private[pekko] def stopped(localName: LocalName): Unit =
    residents.stopped(localName)
}

object PekkoPlatform extends PlatformStarts with PlatformJoins {
  private[pekko] override val scopes: Scopes = Scopes.owned

  /** `system` の上にコンテナーを作ります。`system` は利用する側のもので、コンテナーを閉じても止めません。
    *
    * Play Framework のように、`ActorSystem` を外で管理する場合に使います。
    */
  def on(system: ClassicActorSystemProvider): PlatformEntries =
    PlatformEntries(Scopes.on(system))
}
