package io.github.kijuky.jade.scaladsl

/** 起動時の引数です。 */
def arguments(using agent: JadeAgent): Seq[AnyRef] =
  Option(agent.getArguments).fold(Nil)(_.toSeq)

/** 起動時の引数のうち、`key=value` の形のものの値です。 */
def argumentValues(key: String)(using JadeAgent): Seq[String] =
  arguments.collect { case s"$name=$value" if name == key => value }

def argument(key: String)(using JadeAgent): Option[String] =
  argumentValues(key).headOption
