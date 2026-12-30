val jadeVersion = "4.6.1"
val lgpl =
  Seq(
    License(
      "LGPL-2.1",
      uri("https://www.gnu.org/licenses/old-licenses/lgpl-2.1.txt")
    )
  )

// 出来上がる jar が動く Java のバージョンです。ビルドに使う JDK (.tool-versions) とは別の指定です
val javaRelease = "25"
val scala3Version = "3.10.1"
val parserCombinatorsVersion = "2.5.0"
val scodecVersion = "2.3.3"

// テストのユーティリティも使う依存です
val withTests = "compile->compile;test->test"

// Scala のサブプロジェクトで共通の設定です
lazy val scala3Settings =
  Seq(
    scalaVersion := scala3Version,
    scalacOptions ++= Seq(
      "-java-output-version",
      javaRelease,
      "-no-indent",
      "-old-syntax",
      "-deprecation",
      "-feature",
      "-Werror",
      "-Wunused:all"
    ),
    semanticdbEnabled := true,
    libraryDependencies += "org.scalameta" %% "munit" % "1.3.7" % Test,
    // JADE の Runtime は JVM に 1 つなので、テストは別の JVM で、スイートを 1 つずつ動かします
    // 失敗したテストだけを表示します
    Test / testOptions += Tests.Argument(TestFrameworks.MUnit, "--log=failure"),
    Test / javaOptions ++= Seq(
      "--sun-misc-unsafe-memory-access=allow"
    ),
    Test / fork := true,
    Test / testForkedParallel := false
  )

// Scala で書いたモジュールです。JADE を参照して書いた部分があるか、その上に作るので、JADE と同じ LGPL です
def lgplModule(id: String): Project =
  Project(id, file(id)).settings(scala3Settings, name := id, licenses := lgpl)

// .scalafix.conf の EtaExpand と ReplacePlaceholder です
ThisBuild / scalafixDependencies += "com.github.xuwei-k" %% "scalafix-rules" % "0.6.31"

lazy val root =
  project
    .in(file("."))
    // JADE と、実行環境によらない部分です
    .aggregate(jade, `jade-for-scala`, `jade-common`)
    .settings(publish / skip := true)

// JADE 本体です。取得元の Java のソースをビルドします
lazy val jade =
  project
    .in(file("jade"))
    .enablePlugins(JavaccPlugin, IdljPlugin)
    .settings(
      name := s"jade-$jadeVersion",
      moduleName := s"jade-$jadeVersion",
      // この jar の POM に書くライセンスです。中身は取得元の JADE なので、LGPL のままです
      licenses := lgpl,
      description := s"Unofficial redistribution of JADE (Java Agent DEvelopment Framework) $jadeVersion, originally developed by Telecom Italia. Not affiliated with or endorsed by Telecom Italia.",
      developers += Developer(
        "jade-team",
        "JADE Team (original author, Telecom Italia S.p.A.)",
        "",
        uri("https://jade.tilab.com/")
      ),
      // Java だけのライブラリなので、Scala のライブラリもバージョンの接尾辞も付けません
      autoScalaLibrary := false,
      crossPaths := false,
      libraryDependencies ++= glassfishCorba :+ OriginalTestSuite.junit,
      libraryDependencies ++= Seq(
        "commons-codec" % "commons-codec" % "1.23.0",
        "com.toedter" % "jcalendar" % "1.4"
      ),
      Compile / javacOptions := Seq(
        "--release",
        javaRelease,
        "-encoding",
        "UTF-8",
        "-nowarn"
      ),
      // 元の Javadoc コメントは直さないので、lint は切ります
      Compile / doc / javacOptions := Seq(
        "--release",
        javaRelease,
        "-encoding",
        "UTF-8",
        "-Xdoclint:none",
        "-quiet",
        "-notimestamp"
      ),
      // -oldImplBase は、jade.mtp.iiop が継承する _MTSImplBase を生成します
      idljOptions := Seq("-fall", "-oldImplBase"),
      // jade.core.VersionManager がこの節を読みます
      Compile / packageBin / packageOptions +=
        JadeManifest.of(jadeVersion, version.value)
    )

// JADE を Scala 3 らしく書くためのライブラリです
lazy val `jade-for-scala` =
  project
    .in(file("jade-for-scala"))
    .dependsOn(jade % withTests)
    .settings(
      scala3Settings,
      name := "jade-for-scala",
      description := "Idiomatic Scala 3 syntax for JADE (Java Agent DEvelopment Framework)."
    )

// Pekko にも ZIO にも依存しない、メッセージのモデルとコーデックです。
// ACL、HTTP の MTP のエンベロープ、JICP、JADE-S の暗号を、どの実行環境の実装からも使えるようにします
lazy val `jade-common` =
  lgplModule("jade-common")
    .settings(
      description := "Runtime-independent FIPA ACL, envelope, JICP and JADE-S codecs shared by jade-on-pekko and jade-on-zio.",
      libraryDependencies ++= Seq(
        "org.scala-lang.modules" %% "scala-parser-combinators" % parserCombinatorsVersion,
        "org.scodec" %% "scodec-core" % scodecVersion
      )
    )
