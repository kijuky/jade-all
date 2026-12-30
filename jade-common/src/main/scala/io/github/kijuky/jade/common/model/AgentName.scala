package io.github.kijuky.jade.common.model

import java.util.Locale

/** エージェントの名前の比べ方です。JADE と同じく、大文字と小文字を区別しません。 */
private[jade] object AgentName {

  /** レジストリを引くための鍵です。 */
  def key(name: String): String =
    name.toLowerCase(Locale.ROOT)

  /** 配送の失敗を通知する、AMS の名前です。 */
  val Ams: LocalName = LocalName("ams")

  /** プラットフォームの一部の、AMS と DF かどうかです。 */
  def isSystem(name: String): Boolean =
    key(name) == Ams || key(name) == "df"
}
