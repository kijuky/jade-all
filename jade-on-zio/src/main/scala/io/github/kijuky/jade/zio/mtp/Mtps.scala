package io.github.kijuky.jade.zio.mtp

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress
import zio.Exit
import zio.Promise
import zio.Ref
import zio.Scope
import zio.Task
import zio.UIO
import zio.ZEnvironment
import zio.ZIO

import java.io.IOException

/** プラットフォームの MTP の集まりです。HTTP に、後から足せます。
  *
  * @param scope 足した MTP の待ち受けは、これを閉じるとやめます
  */
private[zio] final class Mtps private (
    installed: Ref[Vector[Mtp]],
    scope: Scope
) {

  /** MTP を足して、相手に通知するアドレスを返します。始められなければ、途中まで作ったものを残しません。
    *
    * 足し終える前に届いたメッセージは、返事も同じ MTP で送れるように、足し終えるまで待たせます。
    */
  def install(
      provider: MtpProvider,
      inbound: (AclMessage, Seq[AgentId]) => UIO[Unit]
  ): Task[TransportAddress] =
    for {
      ready <- Promise.make[Nothing, Unit]
      own <- scope.fork
      opened <-
        provider
          .open((message, to) => ready.await *> inbound(message, to))
          .provideEnvironment(ZEnvironment(own))
          .onError(cause => ready.interrupt *> own.close(Exit.failCause(cause)))
      _ <- installed.update(_ :+ opened.head)
      _ <- ready.succeed(())
    } yield opened.last

  /** `address` に送れる MTP で送ります。無ければ失敗します。 */
  def send(
      address: TransportAddress,
      to: AgentId,
      message: AclMessage
  ): Task[Unit] =
    installed
      .modify(all => (all, all))
      .flatMap(
        _.find(_.handles(address))
          .fold(ZIO.fail(IOException("no MTP for this address")))(
            _.send(address, to, message)
          )
      )
}

private[zio] object Mtps {

  /** `http` だけを持つ集まりです。 */
  def make(http: Mtp): ZIO[Scope, Nothing, Mtps] =
    for {
      scope <- ZIO.scopeWith(_.fork)
      installed <- Ref.make(Vector(http))
    } yield Mtps(installed, scope)
}
