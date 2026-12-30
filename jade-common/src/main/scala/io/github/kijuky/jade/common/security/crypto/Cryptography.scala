package io.github.kijuky.jade.common.security.crypto

import io.github.kijuky.jade.common.model.LocalName

import java.io.ByteArrayInputStream
import java.io.ByteArrayOutputStream
import java.io.DataInputStream
import java.io.DataOutputStream
import java.nio.charset.StandardCharsets
import java.security.KeyFactory
import java.security.KeyPair
import java.security.KeyPairGenerator
import java.security.PrivateKey
import java.security.PublicKey
import java.security.SecureRandom
import java.security.Signature
import java.security.spec.X509EncodedKeySpec
import java.util.Locale
import javax.crypto.Cipher
import javax.crypto.KeyGenerator
import javax.crypto.spec.GCMParameterSpec
import javax.crypto.spec.IvParameterSpec
import javax.crypto.spec.SecretKeySpec

/** 署名と暗号化の、部品の操作です。
  *
  * 受け取ったものは、相手が指定した方式で確かめるので、方式の名前を引数で受けます。
  */
private[jade] final class Cryptography(algorithms: Algorithms) {
  private val random = SecureRandom()

  def keyPair(): KeyPair = {
    val generator = KeyPairGenerator.getInstance(algorithms.asymmetric)
    generator.initialize(algorithms.asymmetricKeySize, random)
    generator.generateKeyPair()
  }

  def publicKey(encoded: Array[Byte]): PublicKey =
    KeyFactory
      .getInstance(algorithms.asymmetric)
      .generatePublic(X509EncodedKeySpec(encoded))

  def sign(key: PrivateKey, data: Array[Byte]): Array[Byte] =
    sign(algorithms.signature, key, data)

  private def sign(
      algorithm: String,
      key: PrivateKey,
      data: Array[Byte]
  ): Array[Byte] = {
    val signature = Signature.getInstance(algorithm)
    signature.initSign(key, random)
    signature.update(data)
    signature.sign()
  }

  def verify(
      algorithm: String,
      key: PublicKey,
      data: Array[Byte],
      signed: Array[Byte]
  ): Boolean = {
    val signature = Signature.getInstance(algorithm)
    signature.initVerify(key)
    signature.update(data)
    signature.verify(signed)
  }

  private def wrapping(symmetric: String): String =
    if (symmetric.contains('/')) "RSA/ECB/OAEPWithSHA-256AndMGF1Padding"
    else "RSA/ECB/PKCS1Padding"

  private def keyAlgorithm(symmetric: String): String =
    symmetric.takeWhile(_ != '/')

  // IV を使う方式では、暗号文の前に IV を付けます
  private def ivLength(symmetric: String, cipher: Cipher): Int =
    if (symmetric.contains("/GCM/")) 12
    else if (symmetric.contains("/CBC/")) cipher.getBlockSize
    else 0

  private def parameters(symmetric: String, iv: Array[Byte]) =
    if (symmetric.contains("/GCM/")) Some(GCMParameterSpec(128, iv))
    else Option.when(iv.nonEmpty)(IvParameterSpec(iv))

  /** 使い捨ての鍵で暗号化して、その鍵を相手の公開鍵で包みます。包んだ鍵と、暗号文を返します。 */
  def encrypt(
      receiver: PublicKey,
      data: Array[Byte]
  ): (Array[Byte], Array[Byte]) = {
    val symmetric = algorithms.symmetric
    val generator = KeyGenerator.getInstance(keyAlgorithm(symmetric))
    generator.init(algorithms.symmetricKeySize, random)
    val session = generator.generateKey()
    val cipher = Cipher.getInstance(symmetric)
    val iv = Array.ofDim[Byte](ivLength(symmetric, cipher))
    random.nextBytes(iv)
    parameters(symmetric, iv).fold(
      cipher.init(Cipher.ENCRYPT_MODE, session, random)
    )(cipher.init(Cipher.ENCRYPT_MODE, session, _, random))
    val wrapper = Cipher.getInstance(wrapping(symmetric))
    wrapper.init(Cipher.ENCRYPT_MODE, receiver, random)
    (wrapper.doFinal(session.getEncoded), iv ++ cipher.doFinal(data))
  }

  def decrypt(
      symmetric: String,
      own: PrivateKey,
      wrapped: Array[Byte],
      data: Array[Byte]
  ): Array[Byte] = {
    val wrapper = Cipher.getInstance(wrapping(symmetric))
    wrapper.init(Cipher.DECRYPT_MODE, own)
    val session =
      SecretKeySpec(wrapper.doFinal(wrapped), keyAlgorithm(symmetric))
    val cipher = Cipher.getInstance(symmetric)
    val (iv, body) = data.splitAt(ivLength(symmetric, cipher))
    parameters(symmetric, iv).fold(
      cipher.init(Cipher.DECRYPT_MODE, session)
    )(cipher.init(Cipher.DECRYPT_MODE, session, _))
    cipher.doFinal(body)
  }
}

private[jade] object Cryptography {

  /** 個数の後に、長さと中身を並べます。 */
  def pack(parts: Seq[Array[Byte]]): Array[Byte] = {
    val bytes = ByteArrayOutputStream()
    val out = DataOutputStream(bytes)
    out.writeInt(parts.size)
    parts.foreach(part => {
      out.writeInt(part.length)
      out.write(part)
    })
    out.flush()
    bytes.toByteArray
  }

  def unpack(data: Array[Byte]): Seq[Array[Byte]] = {
    val in = DataInputStream(ByteArrayInputStream(data))
    Seq.fill(in.readInt())(in.readNBytes(in.readInt()))
  }

  /** 鍵の所有者を、プラットフォームが保証するときの署名の対象です。 */
  def certified(agent: LocalName, publicKey: Array[Byte]): Array[Byte] =
    pack(
      Seq(
        agent.toLowerCase(Locale.ROOT).getBytes(StandardCharsets.UTF_8),
        publicKey
      )
    )
}
