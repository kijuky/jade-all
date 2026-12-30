// Written with reference to JADE 4.6.0. Notice added on 2026-12-29.
// Copyright (C) 2000 CSELT S.p.A. and Telecom Italia S.p.A. (JADE), 2026 kijuky. LGPL 2.1.

package io.github.kijuky.jade.common.jicp.frontend

import scala.concurrent.Future

/** FrontEnd の代わりに、プラットフォームに居るコンテナーです。 */
private[jade] trait BackEnd {

  /** 作るように頼まれたときに返す、エージェントの本当の名前などです。 */
  def properties: Seq[(String, String)]

  /** FrontEnd がエージェントを通知し直し始めます。終わるまで、知らないエージェントの送信は取っておきます。 */
  def resynchronising(): Unit

  /** FrontEnd がエージェントを通知し直し終えました。 */
  def resynchronised(): Unit

  /** FrontEnd からのコマンドに答えます。 */
  def handle(command: FrontCommand): Future[FrontCommand]

  def close(): Unit
}
