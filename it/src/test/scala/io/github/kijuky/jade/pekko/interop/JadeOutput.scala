package io.github.kijuky.jade.pekko.interop

/** 失敗したテストが起動した JADE の出力を表示します。 */
private[jade] trait JadeOutput extends munit.FunSuite {

  override def munitTestTransforms: List[TestTransform] =
    super.munitTestTransforms :+ TestTransform(
      "jade-output",
      test => {
        test.withBodyMap(_.transform(result => {
          val outputs = JadeProcesses.outputs()
          if (result.isFailure) outputs.foreach(System.out.println)
          result
        })(using munitExecutionContext))
      }
    )
}
