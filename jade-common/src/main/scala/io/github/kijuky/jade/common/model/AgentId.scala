package io.github.kijuky.jade.common.model

/** FIPA の agent-identifier です。
  *
  * @param name `エージェント@プラットフォーム` の形の名前
  * @param addresses このエージェントに届けるための MTP のアドレス
  * @param resolvers このエージェントのロケーションを尋ねる相手
  * @param userSlots ユーザー定義の項目。名前に `X-` は付けません
  */
final case class AgentId(
    name: String,
    addresses: Seq[TransportAddress],
    resolvers: Seq[AgentId],
    userSlots: Map[String, String]
) {
  def localName: LocalName =
    LocalName(name.takeWhile(_ != '@'))

  def platformName: Option[PlatformName] =
    Option(name.dropWhile(_ != '@').drop(1))
      .filter(_.nonEmpty)
      .map(PlatformName.apply)

  /** `platform` のエージェントだと名乗る名前かを返します。プラットフォームを書かない名前も含みます。 */
  private[jade] def claims(platform: PlatformName): Boolean =
    platformName.forall(_.equalsIgnoreCase(platform))
}

object AgentId {

  /** 名前とアドレスだけの識別子です。 */
  def apply(name: String, addresses: Seq[TransportAddress]): AgentId =
    AgentId(name, addresses, Nil, Map.empty)

  /** アドレスの無い識別子です。 */
  def apply(name: String): AgentId =
    AgentId(name, Nil)
}
