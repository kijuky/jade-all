package io.github.kijuky.jade.zio.jicp

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.jicp.codec.JicpLink
import io.github.kijuky.jade.common.local.AgentControl
import io.github.kijuky.jade.common.local.IntraPlatform
import io.github.kijuky.jade.common.local.Topics
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.security.crypto.Keyring
import io.github.kijuky.jade.zio.Assembly
import io.github.kijuky.jade.zio.Residents
import io.github.kijuky.jade.zio.ZioPlatform
import io.github.kijuky.jade.zio.delivery.Router
import zio.Promise
import zio.Scope
import zio.ZIO

import java.util.concurrent.atomic.AtomicReference

/** JICP でほかのコンテナーと話すコンテナーの部品です。
  *
  * プラットフォームは、メインコンテナーに参加するか、メインコンテナーになってから、[[assemble]] でできあがります。
  * それまでに届いたメッセージとコマンドは、できあがるまで待たせます。
  *
  * @param link JICP のコマンドを送るインターフェースです
  * @param bind JICP のコマンドのハンドラーを、後から渡します
  */
private[zio] final case class Wiring(
    engine: ZioEngine,
    security: Security,
    residents: Residents,
    topics: Topics,
    keyring: AtomicReference[Option[Keyring]],
    routed: Promise[Nothing, Router],
    ready: Promise[Nothing, ZioPlatform],
    address: TransportAddress,
    link: JicpSockets,
    bind: JicpLink.Bind
) {

  /** ほかのコンテナーから、このコンテナーのエージェントに配り、操作するインターフェースです。 */
  def agents(adjust: AgentControl => AgentControl): ContainerAgents =
    ContainerAgents(
      residents,
      topics,
      keyring,
      ready,
      address,
      engine,
      adjust
    )

  /** `intra` を通してプラットフォームに加わったコンテナーを組み立てます。 */
  def assemble(
      name: PlatformName,
      intra: IntraPlatform
  ): ZIO[Scope, Nothing, ZioPlatform] =
    Assembly
      .assemble(
        name,
        Seq(address),
        security,
        residents,
        Some(intra),
        topics,
        keyring,
        engine,
        link.address.host
      )
      .tap(platform => {
        routed.succeed(platform.router) *> ready.succeed(platform)
      })
}

private[zio] object Wiring {

  /** `local` で JICP のコマンドを、`http` で HTTP の MTP を受け付け始めます。 */
  def make(
      local: Endpoint,
      http: Endpoint,
      security: Security
  ): ZIO[Scope, Throwable, Wiring] =
    for {
      engine <- ZioEngine.make
      residents <- Residents.make
      routed <- Promise.make[Nothing, Router]
      ready <- Promise.make[Nothing, ZioPlatform]
      address <- Assembly.http(http, security, routed)
      opened <- JicpSockets.open(local, security, engine)
    } yield Wiring(
      engine,
      security,
      residents,
      Topics(),
      AtomicReference(Option.empty[Keyring]),
      routed,
      ready,
      address,
      opened.head,
      opened.last
    )
}
