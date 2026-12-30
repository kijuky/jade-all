package io.github.kijuky.jade.pekko.cluster

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.df.AgentDescription
import io.github.kijuky.jade.common.df.DfCodec
import io.github.kijuky.jade.common.df.Operation
import io.github.kijuky.jade.common.df.Service
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.net.ServerSocket
import java.time.Clock
import java.util.concurrent.ConcurrentHashMap
import scala.Predef
import scala.annotation.tailrec
import scala.concurrent.Await
import scala.concurrent.Future
import scala.concurrent.Promise
import scala.concurrent.duration.*
import scala.util.Failure
import scala.util.Random
import scala.util.Success
import scala.util.Try

/** プラットフォームを動かすテストで使うユーティリティです。 */
private[jade] object ContainerTools {

  def await[A](future: Future[A]): A =
    Await.result(future, 30.seconds)

  private val handedOut = ConcurrentHashMap.newKeySet[Int]()

  /** 後で待ち受けるためのポートです。OS が自分で割り当てる範囲に選ばせると、使う前に別の接続に取られるので、
    * それより下から選びます。同じ番号は 2 度渡しません。
    */
  @tailrec
  def freePort: Port = {
    val number = 20000 + Random.nextInt(12000)
    if (handedOut.add(number) && Try(ServerSocket(number).close()).isSuccess)
      Port(number)
    else freePort
  }

  // ほかのコンテナーが参加する先のポートです。メインコンテナーだけが持ちます
  def joinPort(main: PekkoPlatform): Port =
    main.containerPort.getOrElse(sys.error("no container port"))

  val echo: PekkoAgent =
    PekkoAgent(context => {
      Behaviors.receiveMessage[AclMessage](message => {
        context.send(
          message.reply(Performative.Inform, s"pekko:${message.content}")
        )
        Behaviors.same
      })
    })

  def pekkoAsks(
      platform: PekkoPlatform,
      asker: String,
      to: String
  ): String = {
    val got = Promise[String]()
    val definition =
      PekkoAgent(context => {
        context.send(
          AclMessage(
            performative = Performative.Request,
            receivers = Seq(platform.agentId(LocalName(to))),
            content = "こんにちは"
          )
        )
        Behaviors.receiveMessage[AclMessage](message => {
          got.success(message.content)
          Behaviors.stopped
        })
      })
    await(platform.spawn(LocalName(asker), definition))
    Await.result(got.future, 30.seconds)
  }

  /** 自分を登録してから echo のサービスを探し、見つかった名前を返します。 */
  def pekkoSearches(platform: PekkoPlatform): Seq[String] = {
    val found = Promise[Seq[String]]()
    val df = platform.agentId(LocalName("df"))
    val definition =
      PekkoAgent(context => {
        val own = AgentDescription(Some(context.id), Seq(Service("pekko", "p")))
        context.send(DfCodec.message(df, Operation.Register, own))
        Behaviors.receiveMessage[AclMessage](_ => {
          val wanted = AgentDescription(None, Seq(Service("echo")))
          context.send(DfCodec.message(df, Operation.Search, wanted))
          Behaviors.receiveMessage[AclMessage](result => {
            val descriptions = DfCodec.readResult(result.content)
            val names = descriptions.toOption.toSeq.flatten.flatMap(_.agent)
            found.success(names.map(_.localName))
            Behaviors.stopped
          })
        })
      })
    await(platform.spawn(LocalName("searching"), definition))
    Await.result(found.future, 30.seconds)
  }

  /** 別の JVM の JADE の起動が終わるまで、参加とエージェントの起動をやり直します。
    *
    * @param name 起動を確かめるためのエージェントの名前です
    */
  def joinWhenReady(
      port: Port,
      security: Security,
      name: String,
      agent: PekkoAgent
  )(using Clock): PekkoPlatform = {
    @tailrec
    def attempt(tries: Int): PekkoPlatform = {
      val joined =
        Try {
          val joining =
            PekkoPlatform.join(
              Endpoint.loopback(port),
              Endpoint.loopback(Port.Any),
              Port.Any,
              security
            )
          val member = await(joining)
          Try(await(member.spawn(LocalName(name), agent))) match {
            case Success(_)     => member
            case Failure(error) =>
              member.close()
              throw error
          }
        }
      // recover の中で呼ぶと末尾再帰にならないので、match で分けます
      joined match {
        case Success(member)         => member
        case Failure(_) if tries > 0 =>
          Thread.sleep(500)
          attempt(tries - 1)
        case Failure(error) => throw error
      }
    }
    attempt(40)
  }
}
