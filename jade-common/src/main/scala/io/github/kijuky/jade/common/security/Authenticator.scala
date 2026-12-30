package io.github.kijuky.jade.common.security

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import javax.security.auth.callback.Callback
import javax.security.auth.callback.CallbackHandler
import javax.security.auth.callback.NameCallback
import javax.security.auth.callback.PasswordCallback
import javax.security.auth.callback.UnsupportedCallbackException
import javax.security.auth.login.LoginContext
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** ユーザーを確かめる方法です。JADE-S の `loginmodule` にあたります。 */
trait Authenticator {
  def authenticate(credentials: Credentials): Boolean
}

object Authenticator {

  /** JADE-S の Simple です。`ユーザー名 パスワード` の行のファイルで確かめます。 */
  def passwordFile(file: Path): Authenticator =
    credentials => {
      Files
        .readAllLines(file, StandardCharsets.UTF_8)
        .asScala
        .exists(line => {
          line.trim.split("\\s+", 2) match {
            case Array(user, password) =>
              user == credentials.user && password == credentials.password
            case _ => false
          }
        })
    }

  /** JAAS の設定 `name` の LoginModule で確かめます。Unix、NT、Kerberos などを使えます。
    *
    * 設定ファイルは、システムプロパティ `java.security.auth.login.config` で指定します。
    */
  def jaas(name: String): Authenticator =
    credentials => {
      val handler: CallbackHandler = _.foreach(answer(credentials, _))
      Try({
        val context = LoginContext(name, handler)
        context.login()
        context.logout()
      }).isSuccess
    }

  /** JADE-S の SingleUser です。ユーザーを確かめません。 */
  val singleUser: Authenticator = _ => true

  private def answer(credentials: Credentials, callback: Callback): Unit = {
    callback match {
      case name: NameCallback         => name.setName(credentials.user)
      case password: PasswordCallback =>
        password.setPassword(credentials.password.toCharArray)
      case other => throw UnsupportedCallbackException(other)
    }
  }
}
