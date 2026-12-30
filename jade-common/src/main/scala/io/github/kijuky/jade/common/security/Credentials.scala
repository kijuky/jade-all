package io.github.kijuky.jade.common.security

import io.github.kijuky.jade.common.model.UserName

import scala.PartialFunction

/** ユーザーの名前とパスワードです。 */
final case class Credentials(user: UserName, password: String) {

  // パスワードは、ログに出しません
  override def toString: String =
    s"Credentials($user)"
}

/** JADE-S の `logincallback` の入力方法のうち、Cmdline と Text です。画面で尋ねる Dialog は持ちません。 */
object Credentials {

  /** Cmdline の形です。`ユーザー名:パスワード` を読みます。 */
  def parse(line: String): Option[Credentials] =
    PartialFunction.condOpt(line.split(":", 2)) {
      case Array(user, password) if user.nonEmpty =>
        Credentials(UserName(user), password)
    }

  /** Text の形です。端末で尋ねます。端末が無ければ `None` です。 */
  def prompt(): Option[Credentials] =
    for {
      console <- Option(System.console())
      user <- Option(console.readLine("username: "))
      password <- Option(console.readPassword("password: "))
    } yield Credentials(UserName(user), String(password))
}
