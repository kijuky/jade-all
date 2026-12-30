package io.github.kijuky.jade.common.jicp.codec

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.NodeRef

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** JICP でコマンドを送受信するリンクです。TCP の扱いは、実行環境ごとに書きます。 */
private[jade] trait JicpLink {

  /** コマンドを受け付けているアドレスです。 */
  def address: Endpoint

  /** コマンドを送ります。応答が届くと完了します。 */
  def call(to: Endpoint, command: Command): Future[Command]

  /** ノードのすべての宛先にコマンドを送ります。 */
  def callAll(node: NodeRef, command: Command): Future[Seq[Command]] =
    Future.traverse(node.addresses)(call(_, command))(using
      summon,
      ExecutionContext.parasitic
    )

  /** 受け付けをやめ、開いている接続を切ります。 */
  def close(): Future[Unit]
}

private[jade] object JicpLink {

  /** 受け取ったコマンドのハンドラーです。時間がかかってもかまいません。 */
  type Handler = Command => Future[Command]

  /** `handler` でコマンドを処理するサーバーを作ります。 */
  type Bind = Handler => Future[JicpLink]
}
