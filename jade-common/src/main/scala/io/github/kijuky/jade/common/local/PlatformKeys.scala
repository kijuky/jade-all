package io.github.kijuky.jade.common.local

import io.github.kijuky.jade.common.local.IntraPlatform
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.AgentName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.security.crypto.Algorithms
import io.github.kijuky.jade.common.security.crypto.Cryptography
import io.github.kijuky.jade.common.security.crypto.KeyAuthority
import io.github.kijuky.jade.common.security.crypto.Keyring

import java.security.PublicKey
import java.util.concurrent.atomic.AtomicReference
import scala.collection.concurrent.TrieMap
import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** このコンテナーのエージェントの鍵を扱います。 */
private[jade] final class PlatformKeys(
    name: PlatformName,
    keyring: AtomicReference[Option[Keyring]],
    residents: () => Seq[LocalName],
    intra: Option[IntraPlatform]
)(using executionContext: ExecutionContext) {

  // useKeys より前の登録と、呼び直す前の登録も残すので、Keyring の外に持ちます
  private val trusted = TrieMap.empty[String, PublicKey]

  // 1 つのコンテナーだけのプラットフォームは、自分で保証します
  private val authority = AtomicReference(Option.empty[KeyAuthority])

  def use(algorithms: Algorithms): Future[Unit] =
    for {
      authority <-
        intra
          .fold[Future[Option[Array[Byte]]]](Future.successful(None))(
            _.keys(algorithms)
          )
          .map(_.getOrElse(standaloneAuthority(algorithms)))
      ring <-
        Future({
          val cryptography = Cryptography(algorithms)
          val own = cryptography.publicKey(authority)
          Keyring(name, algorithms, own, trusted)
        })
      _ = keyring.set(Some(ring))
      _ <- Future.traverse(residents())(register(ring, _))
    } yield ()

  /** 鍵を使っていれば、起動するエージェントの鍵の組を作ります。 */
  def registered(localName: LocalName): Future[Unit] =
    keyring.get().fold(Future.unit)(register(_, localName))

  def publicKey(localName: LocalName): Option[PublicKey] =
    keyring.get().flatMap(_.publicKeyOf(localName))

  def trust(agent: AgentId, key: PublicKey): Unit = {
    trusted.put(AgentName.key(agent.name), key)
    ()
  }

  private def standaloneAuthority(algorithms: Algorithms): Array[Byte] = {
    val made = KeyAuthority(algorithms)
    authority.set(Some(made))
    made.publicKey
  }

  private def register(ring: Keyring, localName: LocalName): Future[Unit] =
    Future(ring.cryptography.keyPair()).flatMap(keys => {
      val encoded = keys.getPublic.getEncoded
      // 自分で鍵の証明をするのは、単独のときと、JADE-S のプラットフォームに参加したときです
      authority
        .get()
        .map(own => Future(own.certify(localName, encoded)))
        .orElse(intra.map(_.certify(localName, encoded)))
        .fold(
          Future.failed[Array[Byte]](IllegalStateException("no authority"))
        )(identity)
        .map(ring.add(localName, keys, _))
    })
}
