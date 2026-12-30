package io.github.kijuky.jade.common.security.crypto

import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.LocalName

import scala.collection.concurrent.TrieMap

/** エージェントの公開鍵を預かり、所有者を保証するために署名します。メインコンテナーが持ちます。 */
private[jade] final class KeyAuthority(algorithms: Algorithms) {
  private val cryptography = Cryptography(algorithms)
  private val keys = cryptography.keyPair()
  private val published = TrieMap.empty[String, Array[Byte]]

  /** 証明の確かめに使う公開鍵です。 */
  val publicKey: Array[Byte] = keys.getPublic.getEncoded

  def certify(localName: LocalName, agentKey: Array[Byte]): Array[Byte] = {
    published.put(AgentName.key(localName), agentKey)
    cryptography.sign(
      keys.getPrivate,
      Cryptography.certified(localName, agentKey)
    )
  }

  def keyOf(localName: LocalName): Option[Array[Byte]] =
    published.get(AgentName.key(localName))
}
