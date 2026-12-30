import sbt.*

/** 公式の JADE のテストを動かす設定です。 */
object OriginalTestSuite {

  /** JUnit 4 のテストを動かすライブラリです。 */
  val junit: ModuleID =
    "com.github.sbt" % "junit-interface" % "0.13.3" % Test
}
