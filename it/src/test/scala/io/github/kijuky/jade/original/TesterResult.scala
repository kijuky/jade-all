package io.github.kijuky.jade.original

import test.common.testerAgentControlOntology.TestResult

/** 公式のテスト 1 件の結果です。`message` は、成功なら空です。 */
private[original] final case class TesterResult(
    name: String,
    code: Int,
    message: String
) {
  def line: String =
    Seq(name, code.toString, message).mkString("\t")
}

private[original] object TesterResult {
  def of(result: TestResult): TesterResult =
    TesterResult(
      result.getName,
      result.getResult,
      Option(result.getErrorMsg).fold("")(_.replaceAll("\\s+", " "))
    )

  def parse(line: String): TesterResult =
    line.split("\t", 3) match {
      case Array(name, code, message) =>
        TesterResult(name, code.toInt, message)
      case _ => throw IllegalArgumentException(line)
    }
}
