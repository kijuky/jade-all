package io.github.kijuky.jade.wasm.common

import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.PlatformName

/** ホストの機能を使う権限です。
  *
  * @param capability 機能の名前です
  * @param target 相手です。`*` はすべて、`@jade` はそのプラットフォームのすべて、`echo@jade` はそのエージェントです。`*` と `@jade` に、AMS
  *   と DF は入りません。エージェントを止めたり作ったりできるので、`ams@jade` のように名指しします
  */
final case class Permission(capability: String, target: String) {

  /** `other` で許すことを、すべて許しているかどうかです。 */
  private[wasm] def covers(other: Permission): Boolean =
    capability == other.capability && {
      val own = AgentName.key(target.trim)
      val wanted = AgentName.key(other.target.trim)
      own == wanted || !Permission.isSystem(wanted) &&
      (own == Permission.Anyone || own.startsWith("@") && wanted.endsWith(own))
    }

  /** 相手を絞っていないかどうかです。 */
  private[wasm] def isForAnyone: Boolean = target.trim == Permission.Anyone
}

object Permission {
  private val Anyone = "*"

  /** AMS か DF かどうかです。JADE の `equalsIgnoreCase` で同じになる名前も含めます。 */
  private def isSystem(target: String): Boolean = {
    val local = target.takeWhile(_ != '@').trim
    Seq("ams", "df").exists(_.equalsIgnoreCase(local))
  }

  /** ACL メッセージを、`target` に送ります。 */
  def send(target: String): Permission =
    Permission("send", target)

  /** `target` の受け入れエージェントの所へ移動します。 */
  def move(target: String): Permission =
    Permission("move", target)

  /** 現在時刻を知ります。 */
  val now: Permission = Permission("now", Anyone)

  /** ログに出力します。 */
  val log: Permission = Permission("log", Anyone)

  /** AMS と DF のほかの、誰とでも話せる権限です。 */
  val sendToAnyone: Permission = send(Anyone)

  /** どこへでも移動できる権限です。 */
  val moveAnywhere: Permission = move(Anyone)

  /** `platform` に居るすべてのエージェントを表す相手です。 */
  def everyoneOn(platform: PlatformName): String =
    s"@$platform"
}

/** モジュールが要ると宣言する権限です。宣言は許可ではありません。渡すものは、動かすホストが決めます。
  *
  * @param required 必須かどうかです。必須のものを渡せないホストには、移動できません
  */
final case class Need(permission: Permission, required: Boolean)

object Need {
  def required(permission: Permission): Need =
    Need(permission, true)

  /** 無くても動けるものです。渡されなければ、使ったときに拒否されます。 */
  def optional(permission: Permission): Need =
    Need(permission, false)
}
