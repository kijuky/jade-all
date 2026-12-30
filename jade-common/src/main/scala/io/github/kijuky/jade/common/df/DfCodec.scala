package io.github.kijuky.jade.common.df

import io.github.kijuky.jade.common.acl.AgentIdentifier
import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.acl.ManagementContent
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ConversationId
import io.github.kijuky.jade.common.model.Performative

/** DF とやり取りする内容（FIPA-SL の、FIPA-Agent-Management オントロジー）の読み書きです。 */
object DfCodec {
  val ontology = "FIPA-Agent-Management"
  val language = "fipa-sl"

  /** DF への依頼です。`action` は、応答にそのまま書き戻します。 */
  final case class Request(
      operation: Operation,
      description: AgentDescription,
      action: String,
      maxResults: Option[Int],
      maxDepth: Option[Int],
      searchId: Option[ConversationId]
  )

  /** DF に送る依頼のメッセージです。返事の内容は [[readResult]] で読みます。 */
  def message(
      df: AgentId,
      operation: Operation,
      description: AgentDescription
  ): AclMessage =
    AclMessage(
      Performative.Request,
      Seq(df),
      request(df, operation, description)
    ).copy(language = language, ontology = ontology, protocol = "fipa-request")

  private def request(
      df: AgentId,
      operation: Operation,
      description: AgentDescription
  ): String = {
    val unlimited =
      Option.when(operation == Operation.Search)(
        Seq(":max-results" -> Expression.Verbatim("-1"))
      )
    request(df, operation, description, unlimited)
  }

  /** 連合している DF に、検索を引き継ぐ依頼の内容です。 */
  private[jade] def delegation(
      df: AgentId,
      description: AgentDescription,
      maxResults: Int,
      maxDepth: Int,
      searchId: ConversationId
  ): String = {
    val constraints =
      Seq(
        ":max-depth" -> Expression.Verbatim(maxDepth.toString),
        ":max-results" -> Expression.Verbatim(maxResults.toString),
        ":search-id" -> Expression.Atom(searchId)
      )
    request(df, Operation.Search, description, Some(constraints))
  }

  private def request(
      df: AgentId,
      operation: Operation,
      description: AgentDescription,
      limits: Option[Seq[(String, Expression)]]
  ): String = {
    val constraints =
      limits.map(values => {
        Expression.list("search-constraints", Expression.slots(values))
      })
    val body =
      Expression.list(
        operation.wireName,
        DescriptionCodec.write(description) +: constraints.toSeq
      )
    val action = Expression.list("action", Seq(AgentIdentifier.write(df), body))
    Expression.Group(Seq(action)).render
  }

  def readRequest(content: String): Either[String, Request] =
    ManagementContent.read(content).flatMap(request => {
      for {
        operation <-
          Operation
            .of(request.operation)
            .toRight(s"unknown operation: ${request.operation}")
        description <- request.arguments.headOption.toRight("no description")
      } yield {
        val constraints =
          request.arguments
            .lift(1)
            .fold(Map.empty)(ManagementContent.fields)
        def number(name: String) =
          constraints.get(name).flatMap(_.text.toIntOption)
        Request(
          operation,
          DescriptionCodec.read(description),
          request.action,
          number(":max-results"),
          number(":max-depth"),
          constraints.get(":search-id").map(found => ConversationId(found.text))
        )
      }
    })

  def done(request: Request): String =
    ManagementContent.done(request.action)

  def result(request: Request, found: Seq[AgentDescription]): String =
    ManagementContent.result(request.action, found.map(DescriptionCodec.write))

  /** 購読の通知の内容です。`iota` は、購読の依頼に書かれた式です。 */
  private[jade] def notification(
      iota: Expression,
      found: Seq[AgentDescription]
  ): String = {
    val items = Expression.list("sequence", found.map(DescriptionCodec.write))
    Expression.Group(
      Seq(Expression.list("=", Seq(Expression.Verbatim(iota.echo), items)))
    ).render
  }

  /** 購読の依頼 `((iota ?x (result (action df (search 条件 ...)) ?x)))` を読みます。 */
  private[jade] def readSubscription(
      content: String
  ): Either[String, (Expression, AgentDescription)] =
    Expression.parse(content).flatMap {
      case Expression.Group(
            Seq(
              iota @ Expression.Group(
                Seq(
                  Expression.Atom("iota"),
                  _,
                  Expression.Group(Seq(Expression.Atom("result"), action, _))
                )
              )
            )
          ) =>
        action match {
          case Expression.Group(
                Seq(
                  _,
                  _,
                  Expression.Group(Expression.Atom("search") +: wanted +: _)
                )
              ) =>
            Right((iota, DescriptionCodec.read(wanted)))
          case _ => Left("not a search")
        }
      case _ => Left("not a subscription")
    }

  /** 検索の応答から、見つかった説明を読みます。 */
  def readResult(content: String): Either[String, Seq[AgentDescription]] =
    Expression.parse(content).flatMap {
      case Expression.Group(
            Seq(
              Expression.Group(
                Seq(Expression.Atom("result"), _, Expression.Group(_ +: found))
              )
            )
          ) =>
        Right(found.map(DescriptionCodec.read))
      case _ => Left("not a result")
    }
}
