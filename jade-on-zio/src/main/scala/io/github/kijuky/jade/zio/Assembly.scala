package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.ams.AgentPlacement
import io.github.kijuky.jade.common.ams.JadeManagement
import io.github.kijuky.jade.common.local.IntraPlatform
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.local.PlatformKeys
import io.github.kijuky.jade.common.local.Topics
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.security.Guard
import io.github.kijuky.jade.common.security.crypto.Keyring
import io.github.kijuky.jade.common.security.crypto.Unsealing
import io.github.kijuky.jade.zio.agents.Directory
import io.github.kijuky.jade.zio.agents.Management
import io.github.kijuky.jade.zio.delivery.Outboxes
import io.github.kijuky.jade.zio.delivery.Router
import io.github.kijuky.jade.zio.jicp.ContainerAgents
import io.github.kijuky.jade.zio.jicp.ZioEngine
import io.github.kijuky.jade.zio.mtp.HttpPost
import io.github.kijuky.jade.zio.mtp.HttpReceiver
import io.github.kijuky.jade.zio.mtp.Mtps
import zio.Promise
import zio.Scope
import zio.Task
import zio.UIO
import zio.ZIO

import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** コンテナーを組み立てます。 */
private[zio] object Assembly {

  /** 1 つのコンテナーだけのプラットフォームです。AMS と DF を起動します。`at` が無ければ待ち受けません。 */
  def standalone(
      name: PlatformName,
      at: Option[Endpoint],
      security: Security
  ): ZIO[Scope, Throwable, ZioPlatform] =
    for {
      engine <- ZioEngine.make
      residents <- Residents.make
      routed <- Promise.make[Nothing, Router]
      addresses <- ZIO.foreach(at.toSeq)(http(_, security, routed))
      keyring = AtomicReference(Option.empty[Keyring])
      host = at.fold(Host.Loopback)(_.host)
      platform <-
        assemble(
          name,
          addresses,
          security,
          residents,
          None,
          Topics(),
          keyring,
          engine,
          host
        )
      _ <- routed.succeed(platform.router)
      _ <- services(platform, host, None, engine)
    } yield platform

  /** HTTP の MTP のエンドポイントです。届いたメッセージは、できあがった `routed` で配ります。 */
  def http(
      at: Endpoint,
      security: Security,
      routed: Promise[Nothing, Router]
  ): ZIO[Scope, Throwable, TransportAddress] =
    HttpReceiver.bind(
      at,
      security,
      (message, to) => routed.await.flatMap(_.receive(message, to))
    )

  // 後から足した終了処理が先に動くので、エージェントは待ち受けより先に止まります
  def assemble(
      name: PlatformName,
      addresses: Seq[TransportAddress],
      security: Security,
      residents: Residents,
      intra: Option[IntraPlatform],
      topics: Topics,
      keyring: AtomicReference[Option[Keyring]],
      engine: ZioEngine,
      host: Host
  ): ZIO[Scope, Nothing, ZioPlatform] =
    for {
      scope <- ZIO.scope
      mtps <- Mtps.make(HttpPost(security.mtp))
      _ <- ZIO.addFinalizer(residents.stopAll)
      outboxes <- Outboxes.make(scope)
      routed <- Promise.make[Nothing, Router]
      ams = AgentId(s"${AgentName.Ams}@$name", addresses)
      observer = Observer.make(name, host, routed, engine)
      router =
        Router(
          name,
          ams,
          deliverLocally(
            residents,
            keyring,
            bounceVia(routed),
            posted(observer)
          ),
          intra.map(sendThrough),
          topics.interested,
          mtps.send,
          outboxes
        )
      _ <- routed.succeed(router)
      names = () => engine.now(residents.names).map(LocalName.apply)
      keys =
        PlatformKeys(name, keyring, names, intra)(using engine.executionContext)
      sending = Sending(router, intra, keyring, engine, observer)
      agents =
        ResidentAgents(residents, topics, intra, keys, sending, observer, scope)
      // HTTP の MTP は、このコンテナーのものです
      container = intra.fold(ContainerName.Main)(_.name)
      _ <-
        ZIO.foreachDiscard(addresses)(address => {
          observer.publish(PlatformEvent.MtpAdded(address, container))
        })
    } yield ZioPlatform(
      name,
      addresses,
      residents,
      router,
      mtps,
      intra,
      keys,
      agents,
      observer
    )

  // このコンテナーに居ない宛先は、参加しているプラットフォームの、ほかのコンテナーへ送ります
  private def sendThrough(
      intra: IntraPlatform
  )(message: AclMessage, to: AgentId): UIO[Unit] =
    ZIO.succeed(intra.send(message, to))

  private def posted(
      observer: Observer
  )(message: AclMessage, to: AgentId): UIO[Unit] =
    observer.observed(PlatformEvent.MessagePosted(message, to), message)

  private def bounceVia(
      routed: Promise[Nothing, Router]
  )(message: AclMessage, to: AgentId, reason: String): UIO[Unit] =
    routed.await.flatMap(_.bounce(message, to, reason))

  /** このコンテナーのエージェントに渡します。居なければ `false` です。
    *
    * 保護されたメッセージは、確かめて元に戻してから渡します。戻せなければ、`bounce` で送信者に通知します。
    */
  def deliverLocally(
      residents: Residents,
      keyring: AtomicReference[Option[Keyring]],
      bounce: (AclMessage, AgentId, String) => UIO[Unit],
      posted: (AclMessage, AgentId) => UIO[Unit]
  )(receiver: AgentId, message: AclMessage): UIO[Boolean] =
    residents
      .find(receiver.localName)
      .flatMap(_.fold(ZIO.succeed(false))(resident => {
        Unsealing
          .open(keyring.get(), message, receiver)
          .fold(
            problem => {
              // 失敗の理由で暗号文を探れないように、送信者には同じ文面を返します
              ZIO.logWarning(
                s"cannot open a message to ${receiver.name}: $problem"
              ) *>
                bounce(message, receiver, "cannot open the message")
            },
            opened => {
              resident.mailbox.offer(opened) *> posted(opened, receiver)
            }
          )
          .as(true)
      }))

  /** AMS と DF を起動します。DF の検索は 100 件までです。`guard` があれば、AMS への依頼の権限を確かめます。 */
  def services(
      platform: ZioPlatform,
      host: Host,
      guard: Option[Guard],
      engine: ZioEngine
  ): Task[Unit] = {
    given ExecutionContext = engine.executionContext
    val address = platform.addresses.headOption.getOrElse(TransportAddress(""))
    val placement =
      AgentPlacement(
        platform.name,
        host,
        () => engine.future(platform.platformNames),
        platform.intra.flatMap(_.admin)
      )
    val management =
      JadeManagement(
        placement,
        Future.successful(ContainerAgents.Control(platform, engine)),
        platform.observer.introspection,
        platform.observer.origins,
        guard
      )
    val names = platform.platformNames.map(_.map(_.toString))
    val ams = Management(platform.name, address, names, management)
    platform.spawn(LocalName(AgentName.Ams), ams.agent) *>
      platform.spawn(Directory.localName, Directory.agent(100)).unit
  }
}
