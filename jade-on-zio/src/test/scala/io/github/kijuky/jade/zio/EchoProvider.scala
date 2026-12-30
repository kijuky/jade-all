package io.github.kijuky.jade.zio

/** create-agent で起動するテストのエージェントです。引数の 1 つ目を、答えの前に付けます。 */
class EchoProvider extends ZioAgentProvider {

  def agent(arguments: Seq[String]): ZioAgent =
    ZioTesting.echo(arguments.headOption.getOrElse("created"))
}
