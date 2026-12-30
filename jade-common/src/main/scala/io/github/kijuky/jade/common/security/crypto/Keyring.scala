package io.github.kijuky.jade.common.security.crypto

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName

import java.security.KeyPair
import java.security.PublicKey
import scala.collection.concurrent.TrieMap

/** 1 つのコンテナーの鍵です。
  *
  * 同じプラットフォームの送信者の鍵は、メインコンテナーの署名（証明）で確かめます。ほかのプラットフォームの送信者の鍵は、[[trust]] で登録したものと比べます。
  *
  * @param platform プラットフォームの名前
  * @param authority 証明に使う、メインコンテナーの公開鍵
  */
private[jade] final class Keyring(
    val platform: PlatformName,
    val algorithms: Algorithms,
    val authority: PublicKey,
    trusted: TrieMap[String, PublicKey]
) {
  val cryptography: Cryptography = Cryptography(algorithms)

  private val owned = TrieMap.empty[String, Keyring.Own]
  val sealing: Sealing = Sealing(this)
  val opening: Opening = Opening(this)

  def add(
      localName: LocalName,
      keys: KeyPair,
      certificate: Array[Byte]
  ): Unit = {
    owned.put(AgentName.key(localName), Keyring.Own(keys, certificate))
    ()
  }

  /** このコンテナーのエージェントの鍵と証明です。 */
  def own(localName: LocalName): Option[Keyring.Own] =
    owned.get(AgentName.key(localName))

  def publicKeyOf(localName: LocalName): Option[PublicKey] =
    own(localName).map(_.keys.getPublic)

  def trust(agent: AgentId, key: PublicKey): Unit = {
    trusted.put(AgentName.key(agent.name), key)
    ()
  }

  def trustedKey(agent: AgentId): Option[PublicKey] =
    trusted.get(AgentName.key(agent.name))
}

private[jade] object Keyring {

  final case class Own(keys: KeyPair, certificate: Array[Byte])

  /** 送信者が自分で付けた、確かめた印を取り除きます。 */
  def unmarked(message: AclMessage): AclMessage =
    message.copy(userParameters = message.userParameters -- Protection.Marks)
}
