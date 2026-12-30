package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.local.IntraPlatform
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.local.PlatformKeys
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.security.Guard
import io.github.kijuky.jade.common.security.Login
import io.github.kijuky.jade.common.security.Realm
import io.github.kijuky.jade.common.security.crypto.Algorithms
import io.github.kijuky.jade.zio.delivery.Router
import io.github.kijuky.jade.zio.jicp.Hosting
import io.github.kijuky.jade.zio.jicp.Joining
import io.github.kijuky.jade.zio.mtp.MtpProvider
import io.github.kijuky.jade.zio.mtp.Mtps
import zio.Scope
import zio.Task
import zio.UIO
import zio.ZIO

import java.nio.file.Path
import java.security.PublicKey

/** ZIO の上で動く、FIPA のプラットフォームのコンテナーです。ほかのプラットフォームとは HTTP の MTP で通信します。[[install]] で、ほかの MTP も足せます。
  *
  * 作り方は [[ZioPlatform.start]]、[[ZioPlatform.local]]、[[ZioPlatform.join]] です。エージェントは、プラットフォームの
  * `Scope` に結んだファイバーで動きます。`Scope` を閉じると、すべてのエージェントが止まります。
  */
final class ZioPlatform private[zio] (
    val name: PlatformName,
    val addresses: Seq[TransportAddress],
    residents: Residents,
    private[zio] val router: Router,
    mtps: Mtps,
    private[zio] val intra: Option[IntraPlatform],
    keys: PlatformKeys,
    agents: ResidentAgents,
    private[zio] val observer: Observer
) {

  /** JADE のメインコンテナーに参加していれば、メインコンテナーが付けたこのコンテナーの名前です。メインコンテナーなら `Main-Container` です。 */
  val containerName: Option[ContainerName] = intra.map(_.name)

  /** JICP のコマンドを受けるポートです。1 つのコンテナーだけのプラットフォームには、ありません。 */
  val containerPort: Option[Port] = intra.map(_.port)

  /** このプラットフォームの `localName` のエージェントの ID です。アドレスは、ほかのプラットフォームから届けるための MTP のアドレスです。 */
  def agentId(localName: LocalName): AgentId =
    AgentId(s"$localName@$name", addresses)

  /** HTTP のほかの MTP を足します。IIOP は `jade-on-zio-iiop` にあります。待ち受けは、`Scope` を閉じるまで続けます。
    *
    * @return 足した MTP のアドレス。相手に通知する [[io.github.kijuky.jade.common.model.AgentId]] のアドレスに使います
    */
  def install(provider: MtpProvider): Task[TransportAddress] =
    mtps
      .install(provider, router.receive)
      .tap(address => {
        val container = containerName.getOrElse(ContainerName.Main)
        ZIO.succeed(intra.foreach(_.mtpInstalled(address))) *>
          observer.publish(PlatformEvent.MtpAdded(address, container))
      })

  /** 参加しているコンテナーを `file` に残し、このメインコンテナーが落ちても、起動し直して呼び戻せるようにします。
    *
    * 落ちた後は、同じ名前とポートで起動して、同じ `file` で呼びます。残っていたコンテナーを呼び戻してから、完了します。
    * JADE のコンテナーが戻るには、FaultRecoveryService が要ります。[[ZioStandby]] で引き継いだメインコンテナーでも使えます。
    */
  def persist(file: Path): Task[Unit] =
    ZIO
      .fromOption(intra)
      .orElseFail(
        UnsupportedOperationException("only a main container can persist")
      )
      .flatMap(found => ZIO.blocking(ZIO.fromFuture(_ => found.persist(file))))

  /** `localName` で `agent` を起動します。名前が使われていれば失敗します。
    *
    * JADE のメインコンテナーに参加していれば、メインコンテナーに名前を登録してから起動します。
    */
  def spawn(localName: LocalName, agent: ZioAgent): Task[AgentId] = {
    val id = agentId(localName)
    agents.spawn(localName, id, agent).as(id)
  }

  /** `localName` のエージェントを止めます。居なければ `false` です。 */
  def kill(localName: LocalName): UIO[Boolean] =
    residents
      .find(localName)
      .flatMap(_.fold(ZIO.succeed(false))(_.stop.succeed(())))

  /** `localName` のエージェントを、`on` なら中断し、そうでなければ再開します。居なければ `false` です。 */
  def suspend(localName: LocalName, on: Boolean): UIO[Boolean] =
    residents
      .find(localName)
      .flatMap(_.fold(ZIO.succeed(false))(resident => {
        resident.mailbox.pause(on) *> observer.paused(localName, on).as(true)
      }))

  /** すべてのエージェントを止め、参加していれば、メインコンテナーから外れます。待ち受けは、`Scope` を閉じるまで続けます。 */
  private[zio] def depart: UIO[Unit] =
    residents.stopAll *>
      intra.fold(ZIO.unit)(found => ZIO.fromFuture(_ => found.close()).ignore)

  /** JADE-S と同じ形の、署名と暗号化を始めます。このコンテナーの、今と後から起動するエージェントに、鍵の組を作ります。
    *
    * JADE-S のメインコンテナーに参加しているなら、鍵の証明はメインコンテナーがします。メインコンテナーが先に始めておきます。
    */
  def useKeys(algorithms: Algorithms): Task[Unit] =
    ZIO.fromFuture(_ => keys.use(algorithms))

  /** `localName` のエージェントの公開鍵です。鍵を使っていないか、居なければ `None` です。 */
  def publicKey(localName: LocalName): Option[PublicKey] =
    keys.publicKey(localName)

  /** ほかのプラットフォームの `agent` の公開鍵を信頼して、その署名を確かめ、暗号化に使います。 */
  def trust(agent: AgentId, key: PublicKey): UIO[Unit] =
    ZIO.succeed(keys.trust(agent, key))

  /** プラットフォーム全体で動いているエージェントの名前です。参加していなければ、このコンテナーのものです。 */
  private[zio] def platformNames: UIO[Seq[LocalName]] = {
    val here = residents.names.map(_.map(LocalName.apply))
    intra.fold(here)(found => {
      ZIO.fromFuture(_ => found.agentNames).orElse(here)
    })
  }

  /** このコンテナーで動いているエージェントの名前です。 */
  def agentNames: UIO[Seq[String]] =
    residents.names

  /** エージェントの外から送ります。送信者は、メッセージに書いたままです。 */
  def send(message: AclMessage): UIO[Unit] =
    router.route(message)
}

object ZioPlatform {

  /** `at` で HTTP の MTP を待ち受けるプラットフォームを起動します。ポートが `Port.Any` なら、空いているポートを使います。
    *
    * 返る `ZioPlatform` は `Scope` の中で使います。`Scope` を閉じると、エージェントを止め、待ち受けもやめます。
    */
  def start(
      name: PlatformName,
      at: Endpoint
  ): ZIO[Scope, Throwable, ZioPlatform] =
    start(name, at, Security.none)

  /** 通信を暗号化します。`security.mtp` があれば、HTTPS で待ち受け、HTTPS の相手もそれで確かめます。 */
  def start(
      name: PlatformName,
      at: Endpoint,
      security: Security
  ): ZIO[Scope, Throwable, ZioPlatform] =
    Assembly.standalone(name, Some(at), security)

  /** 待ち受けないプラットフォームです。ほかのプラットフォームへは送れますが、受け取れません。同じ JVM の中だけで使うときや、テストに使います。 */
  def local(name: PlatformName): ZIO[Scope, Throwable, ZioPlatform] =
    Assembly.standalone(name, None, Security.none)

  /** JADE や jade-on-pekko のコンテナーが参加できる、メインコンテナーです。AMS と DF を持ちます。
    *
    * `containers` で、参加するコンテナーからの JICP のコマンドを受けます。`http` で、ほかのプラットフォームと HTTP の MTP で送受信します。
    */
  def main(
      name: PlatformName,
      containers: Endpoint,
      http: Endpoint
  ): ZIO[Scope, Throwable, ZioPlatform] =
    Hosting.main(name, containers, http, Security.none, None)

  /** 通信を暗号化したメインコンテナーです。`security.containers` があれば、コンテナー間を TLS にします。 */
  def main(
      name: PlatformName,
      containers: Endpoint,
      http: Endpoint,
      security: Security
  ): ZIO[Scope, Throwable, ZioPlatform] =
    Hosting.main(name, containers, http, security, None)

  /** JADE-S のメインコンテナーです。参加するコンテナーのユーザーを `realm` で確かめ、その権限で起動と送信を許します。 */
  def main(
      name: PlatformName,
      containers: Endpoint,
      http: Endpoint,
      security: Security,
      realm: Realm
  ): ZIO[Scope, Throwable, ZioPlatform] =
    Hosting.main(name, containers, http, security, Some(Guard(name, realm)))

  /** `leader` のメインコンテナーのバックアップになります。
    *
    * `leader` が応答しなくなると、`containers` でコマンドを、`http` で HTTP の MTP を受け付けるメインコンテナーになり、
    * 参加していたコンテナーを引き継ぎます。相手は、JADE、jade-on-pekko、jade-on-zio のどのメインコンテナーでもかまいません。
    * 引き継ぐのは、コンテナー、エージェントのロケーション、MTP、トピックです。JADE のレプリケーションと同じく、DF の登録は引き継ぎません。
    */
  def standby(
      leader: Endpoint,
      containers: Endpoint,
      http: Endpoint
  ): ZIO[Scope, Throwable, ZioStandby] =
    Hosting.standby(leader, containers, http, Security.none)

  /** 通信を暗号化したバックアップのメインコンテナーです。`security.containers` があれば、コンテナー間を TLS にします。 */
  def standby(
      leader: Endpoint,
      containers: Endpoint,
      http: Endpoint,
      security: Security
  ): ZIO[Scope, Throwable, ZioStandby] =
    Hosting.standby(leader, containers, http, security)

  /** `leader` の JADE のメインコンテナーに参加します。コマンドの待ち受けと HTTP の MTP は、127.0.0.1 の空いているポートです。 */
  def join(leader: Endpoint): ZIO[Scope, Throwable, ZioPlatform] = {
    val any = Endpoint.loopback(Port.Any)
    join(leader, any, any)
  }

  /** `leader` の JADE のメインコンテナーに、同じプラットフォームのコンテナーとして参加します。
    *
    * `local` で、ほかのコンテナーからの JICP のコマンドを受けます。`http` で、ほかのプラットフォームと HTTP の MTP で送受信します。
    */
  def join(
      leader: Endpoint,
      local: Endpoint,
      http: Endpoint
  ): ZIO[Scope, Throwable, ZioPlatform] =
    join(leader, local, http, Security.none)

  /** 通信を暗号化して参加します。`security.containers` があれば、コンテナー間を TLS にします。 */
  def join(
      leader: Endpoint,
      local: Endpoint,
      http: Endpoint,
      security: Security
  ): ZIO[Scope, Throwable, ZioPlatform] =
    Joining.join(leader, local, http, security, None, identity)

  /** JADE-S のメインコンテナーに、`login` のユーザーとして参加します。 */
  def join(
      leader: Endpoint,
      local: Endpoint,
      http: Endpoint,
      security: Security,
      login: Login
  ): ZIO[Scope, Throwable, ZioPlatform] =
    Joining.join(leader, local, http, security, Some(login), identity)
}
