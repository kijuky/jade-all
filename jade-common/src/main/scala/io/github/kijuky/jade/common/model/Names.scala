package io.github.kijuky.jade.common.model

// 名前と ID の型です。素の文字列や、別の種類の名前は渡せません。文字列としては、そのまま使えます

/** コンテナーの名前です。 */
opaque type ContainerName <: String = String

object ContainerName {

  /** メインコンテナーの名前です。 */
  val Main: ContainerName = "Main-Container"

  def apply(value: String): ContainerName =
    value
}

/** エージェントの、プラットフォームの名前を付けない名前です。 */
opaque type LocalName <: String = String

object LocalName {
  def apply(value: String): LocalName =
    value
}

/** プラットフォームの名前です。 */
opaque type PlatformName <: String = String

object PlatformName {
  def apply(value: String): PlatformName =
    value
}

/** JADE に作らせるエージェントや MTP の、クラスの名前です。 */
opaque type ClassName <: String = String

object ClassName {
  def apply(value: String): ClassName =
    value
}

/** ユーザーの名前です。 */
opaque type UserName <: String = String

object UserName {
  def apply(value: String): UserName =
    value
}

/** 一連のやり取りを見分ける ID です。空は、設定されていないことを表します。 */
opaque type ConversationId <: String = String

object ConversationId {
  def apply(value: String): ConversationId =
    value
}

/** 返信との対応を取る、`reply-with` と `in-reply-to` の ID です。空は、設定されていないことを表します。 */
opaque type ReplyId <: String = String

object ReplyId {
  def apply(value: String): ReplyId =
    value
}

/** メッセージの届け先のアドレス (MTP や管理ノードの URL) です。 */
opaque type TransportAddress <: String = String

object TransportAddress {
  def apply(value: String): TransportAddress =
    value
}

/** 権限の操作の名前です。権限の設定ファイルに書く名前と同じです。 */
opaque type PermissionAction <: String = String

object PermissionAction {
  def apply(value: String): PermissionAction =
    value
}

/** ノードの番号です。ノードへのコマンドの宛先になります。0 はプラットフォーム管理です。 */
opaque type NodeId <: Int = Int

object NodeId {
  val Platform: NodeId = 0

  def apply(value: Int): NodeId =
    value
}

/** JICP の枠に付く、やり取りの番号です。 */
opaque type SessionId <: Int = Int

object SessionId {
  def apply(value: Int): SessionId =
    value
}

/** FrontEnd との接続の ID (`mediator-id`) です。 */
opaque type MediatorId <: String = String

object MediatorId {
  def apply(value: String): MediatorId =
    value
}
