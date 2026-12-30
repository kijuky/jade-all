package io.github.kijuky.jade.zio

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.security.crypto.Protection
import zio.Duration
import zio.Promise
import zio.Queue
import zio.Runtime
import zio.Scope
import zio.UIO
import zio.Unsafe
import zio.ZIO

import java.util.concurrent.TimeoutException

/** ZIO の効果を、テストの中で動かすユーティリティです。 */
private[jade] object ZioTesting {

  /** `effect` を動かし、結果を返します。30 秒で終わらなければ失敗します。`Scope` は、終わると閉じます。 */
  def run[A](effect: ZIO[Scope, Throwable, A]): A =
    run(Duration.fromSeconds(30))(effect)

  /** `within` で終わらなければ失敗します。 */
  def run[A](within: Duration)(effect: ZIO[Scope, Throwable, A]): A =
    Unsafe.unsafely(
      Runtime.default.unsafe
        .run(
          ZIO
            .scoped(effect)
            .timeoutFail(TimeoutException("test timed out"))(within)
        )
        .getOrThrowFiberFailure()
    )

  /** 届いたメッセージを、すべて `got` に入れます。 */
  def recorder(got: Queue[AclMessage]): ZioAgent =
    ZioAgent(context => Behaviour.cyclic(context.receive.flatMap(got.offer)))

  /** `topic` に登録し、受け取った内容を、`名前:内容` の形で `got` に入れます。`leave` を受け取ると、登録を外します。
    *
    * 登録すると `ready`、外すと `left` を入れます。
    */
  def subscriber(topic: AgentId, got: Queue[String]): ZioAgent =
    ZioAgent(context => {
      def tell(what: String): UIO[Unit] =
        got.offer(s"${context.id.localName}:$what").unit
      context.register(topic) *> tell("ready") *>
        Behaviour.cyclic(
          context
            .receive
            .flatMap(message => {
              if (message.content == "leave")
                context.deregister(topic) *> tell("left")
              else tell(message.content)
            })
        )
    })

  /** 起動したら `messages` を `protection` を付けて送り、届いた返事を `got` に入れます。 */
  def sender(
      messages: Seq[AclMessage],
      protection: Protection,
      got: Queue[AclMessage]
  ): ZioAgent =
    ZioAgent(context => {
      ZIO.foreachDiscard(messages)(context.send(_, protection)) *>
        Behaviour.cyclic(context.receive.flatMap(got.offer))
    })

  /** `asker` から `to` に REQUEST で尋ね、返事の中身を返します。10 秒で返らなければ `None` です。 */
  def asks(
      platform: ZioPlatform,
      asker: String,
      to: AgentId
  ): ZIO[Any, Throwable, Option[String]] =
    for {
      got <- Promise.make[Nothing, Option[AclMessage]]
      agent =
        ZioAgent(context => {
          context
            .ask(
              AclMessage(Performative.Request, Seq(to), "hello"),
              Duration.fromSeconds(10)
            )
            .flatMap(got.succeed)
        })
      _ <- platform.spawn(LocalName(asker), agent)
      reply <- got.await
    } yield reply.map(_.content)

  /** REQUEST に、`prefix:` を付けた内容の INFORM で答えます。 */
  def echo(prefix: String): ZioAgent =
    ZioAgent(context => {
      Behaviour.cyclic(
        context
          .receive(MessageTemplate.performative(Performative.Request))
          .flatMap(message => {
            context.send(
              message.reply(Performative.Inform, s"$prefix:${message.content}")
            )
          })
      )
    })
}
