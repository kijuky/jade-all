package io.github.kijuky.jade.common.security

import scala.util.Try

/** 暗号の処理の例外を、理由の文字列にします。 */
private[jade] object Attempts {

  def attempt[A](work: => A): Either[String, A] =
    Try(work).toEither.left.map(_.toString)
}
