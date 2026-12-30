package io.github.kijuky.jade.common.security

import io.github.kijuky.jade.common.model.PermissionAction

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import java.util.regex.Pattern
import scala.PartialFunction
import scala.util.matching.Regex
import scala.util.parsing.combinator.RegexParsers

/** JADE-S の権限の種類です。 */
enum PermissionKind {
  case Platform, Container, Agent, Ams, Message
}

/** 確かめる操作です。
  *
  * @param targets `agent-owner` などの条件の名前と、対象の値です
  */
final case class Access(
    kind: PermissionKind,
    action: PermissionAction,
    targets: Seq[(String, String)]
)

/** ポリシーの 1 つの `permission` です。条件が無ければ、どの対象も許します。 */
final case class Grant(
    principal: String,
    kind: PermissionKind,
    constraints: Seq[(String, String)],
    actions: Set[PermissionAction]
) {

  // JADE-S の AuthPermission と同じく、書いていない条件は問いません
  def allows(access: Access): Boolean =
    kind == access.kind && actions.contains(access.action) &&
      access.targets.forall((key, value) => {
        val patterns = constraints.collect({ case (`key`, found) => found })
        patterns.isEmpty || patterns.exists(Grant.matches(_, value))
      })
}

object Grant {

  // `*` はどの文字列にも、`?` は 1 文字に合います。クラス名の `a.b.*` は下のパッケージも含みます
  private def matches(pattern: String, value: String): Boolean = {
    val expression =
      pattern
        .split("(?<=[*?])|(?=[*?])")
        .map({
          case "*"  => ".*"
          case "?"  => "."
          case text => Pattern.quote(text)
        })
        .mkString
    value.matches(expression)
  }
}

/** JADE-S のポリシーです。`grant principal jade.security.Name "ユーザー名"` の権限だけを読みます。 */
final class Policy(val grants: Seq[Grant]) {

  /** @param principal
    *   操作するユーザー。分からなければ `None` で、`*` に許した操作だけができます
    */
  def allows(principal: Option[String], access: Access): Boolean =
    grants.exists(grant => {
      (grant.principal == "*" || principal.contains(grant.principal)) &&
      grant.allows(access)
    })
}

object Policy {

  /** どのユーザーにも、すべてを許します。固有の方針が無いコンテナーで使います。 */
  val unrestricted: Policy =
    Policy(
      PermissionKind.values.toSeq.map(
        Grant(
          "*",
          _,
          Nil,
          Seq(
            "create",
            "kill",
            "suspend",
            "resume",
            "register",
            "deregister",
            "modify",
            "send-to"
          ).map(PermissionAction.apply).toSet
        )
      )
    )

  def load(file: Path): Policy =
    parse(Files.readString(file, StandardCharsets.UTF_8))
      .fold(problem => sys.error(s"cannot read $file: $problem"), identity)

  def parse(text: String): Either[String, Policy] =
    PolicyParser.parseAll(PolicyParser.policy, text) match {
      case PolicyParser.Success(grants, _) => Right(Policy(grants))
      case failure                         => Left(failure.toString)
    }

  // Java のポリシーファイルの書き方です。コードの置き場への権限は、読み飛ばします
  private object PolicyParser extends RegexParsers {
    override protected val whiteSpace: Regex =
      """(\s|//[^\n]*|/\*(?s:.*?)\*/)+""".r

    private val name = """[A-Za-z_][A-Za-z0-9_.$]*""".r
    private val quoted = "\"[^\"]*\"".r ^^ { case s"\"$text\"" => text }

    private val kinds =
      PermissionKind.values
        .map(kind => {
          val prefix = if (kind == PermissionKind.Ams) "AMS" else kind.toString
          s"jade.security.${prefix}Permission" -> kind
        })
        .toMap

    private val principal = "principal" ~> name ~> quoted ^^ Some.apply
    private val code = ("codebase" | "signedBy") ~> quoted ^^^ None

    private val permission =
      "permission" ~> name ~ opt(quoted ~ opt("," ~> quoted)) <~ ";"

    private val grant =
      "grant" ~> repsep(principal | code, opt(",")) ~
        ("{" ~> rep(permission) <~ "}" <~ opt(";")) ^^ {
          case clauses ~ permissions =>
            // コードの置き場を指定した grant は、ユーザーへの権限ではありません
            val user =
              if (clauses.contains(None)) None else clauses.flatten.headOption
            for {
              who <- user.toSeq
              className ~ target <- permissions
              kind <- kinds.get(className)
            } yield {
              val (constraints, actions) =
                target.fold(("", ""))({ case first ~ second =>
                  (first, second.getOrElse(""))
                })
              Grant(
                who,
                kind,
                pairs(constraints),
                words(actions).map(PermissionAction.apply).toSet
              )
            }
        }

    val policy: Parser[Seq[Grant]] = rep(grant) ^^ (_.flatten)

    private def words(text: String): Seq[String] =
      text.split(",").toSeq.map(_.trim).filter(_.nonEmpty)

    // `agent-owner=bob,agent-name=bob-*` の形です。`*` だけや空は、条件なしです
    private def pairs(text: String): Seq[(String, String)] =
      words(text).flatMap(word => {
        PartialFunction.condOpt(word.split("=", 2)) { case Array(key, value) =>
          key.trim -> value.trim
        }
      })
  }
}
