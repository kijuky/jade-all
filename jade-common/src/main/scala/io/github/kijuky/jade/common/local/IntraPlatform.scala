package io.github.kijuky.jade.common.local

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.TransportAddress
import io.github.kijuky.jade.common.security.crypto.Algorithms

import java.nio.file.Path
import scala.annotation.unused
import scala.concurrent.Future

/** 1 つのプラットフォームを、複数のコンテナーに分けるときの相手側です。 */
private[jade] trait IntraPlatform {

  /** ほかのコンテナーからのコマンドを受けるポートです。 */
  def port: Port

  /** 権限を確かめるプラットフォームかどうかです。 */
  def secured =
    false

  /** 署名と暗号化を使い始めます。証明を確かめる公開鍵を返します。 */
  def keys(algorithms: Algorithms): Future[Option[Array[Byte]]]

  /** エージェントの公開鍵を、メインコンテナーに預けて証明をもらいます。 */
  def certify(localName: LocalName, key: Array[Byte]): Future[Array[Byte]]

  /** 同じプラットフォームのエージェントの公開鍵です。 */
  def publicKey(localName: LocalName): Future[Option[Array[Byte]]]

  /** このコンテナーのエージェントが、相手に送ってよいかです。 */
  def maySend(
      @unused sender: AgentId,
      @unused receiver: AgentId
  ): Future[Boolean] =
    Future.successful(true)

  def name: ContainerName

  /** このコンテナーでエージェントが起動しました。ほかのコンテナーに通知し終えると完了します。 */
  def started(id: AgentId): Future[Unit]

  def stopped(id: AgentId): Unit

  /** このコンテナーで、エージェントが自分から中断か再開をしました。 */
  def stateChanged(
      @unused localName: LocalName,
      @unused suspended: Boolean
  ): Future[Unit] =
    Future.unit

  /** プラットフォーム全体の、動いているエージェントのローカル名です。メインコンテナーだけが知っています。 */
  def agentNames: Future[Seq[LocalName]] =
    Future.successful(Nil)

  /** ほかのコンテナーを操作するインターフェースです。メインコンテナーだけが持ちます。 */
  def admin: Option[ContainerAdmin] =
    None

  /** このコンテナーに居ない、同じプラットフォームのエージェントに送ります。 */
  def send(message: AclMessage, receiver: AgentId): Unit

  /** トピックの登録か解除を、ほかのコンテナーに通知します。 */
  def subscription(
      registration: Registration,
      registered: Boolean
  ): Future[Unit]

  /** このコンテナーが足した IIOP のエンドポイントを、ほかのコンテナーに通知します。 */
  def mtpInstalled(address: TransportAddress): Unit = ()

  /** コンテナーの一覧をファイルに残し、前回のものを呼び戻します。メインコンテナーだけができます。 */
  def persist(@unused file: Path): Future[Unit] =
    Future.failed(
      UnsupportedOperationException("only a main container can persist")
    )

  /** バックアップから引き継いだメインコンテナーは、ほかのコンテナーに通知します。 */
  def takeOver(): Future[Unit] =
    Future.unit

  def close(): Future[Unit]
}

/** このコンテナーに配るためのインターフェースです。 */
private[jade] trait LocalAgents {

  /** 居なければ false を返します。 */
  def deliver(message: AclMessage, receiver: AgentId): Boolean

  /** 届けられなかったことを記録して、送信者に通知します。 */
  def undeliverable(
      message: AclMessage,
      receiver: AgentId,
      reason: String
  ): Unit

  def warn(problem: String): Unit

  def topics: Topics

  /** このコンテナーに居るエージェントのローカル名です。 */
  def residents: Seq[LocalName]

  /** イベントを、監視ツールに通知します。 */
  def publish(event: PlatformEvent): Unit

  /** ほかのコンテナーの代わりに、別のプラットフォームへ送ります。 */
  def routeOut(message: AclMessage, receiver: AgentId): Unit

  /** このコンテナーの HTTP の MTP のアドレスです。 */
  def httpAddress: Future[String]

  /** 管理のコマンドを反映するインターフェースです。プラットフォームができあがると使えます。 */
  def control: Future[AgentControl]
}
