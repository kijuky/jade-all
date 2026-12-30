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
val pekkoVersion = "2.0.0"
val pekkoHttpVersion = "2.0.1"
val parserCombinatorsVersion = "2.5.0"
val scodecVersion = "2.3.3"
val endiveVersion = "1.3.1"
// Pekko が使う slf4j-api と同じバージョンにします
val slf4jVersion = "2.0.20"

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
    // テストは、成功すれば静かに終わります。ログは target の下のファイルに出します
    Test / testOptions += Tests.Argument(TestFrameworks.MUnit, "--log=failure"),
    Test / javaOptions ++= Seq(
      "--sun-misc-unsafe-memory-access=allow",
      "-Dpekko.stdout-loglevel=OFF",
      s"-Dorg.slf4j.simpleLogger.logFile=${(ThisBuild / baseDirectory).value}/target/test-${name.value}.log"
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
    .aggregate(jade, `jade-for-scala`, `jade-common`, `jade-iiop-common`)
    // 実行環境ごとのプラットフォームです
    .aggregate(`jade-on-pekko`, `jade-on-pekko-iiop`)
    .aggregate(`jade-on-zio`, `jade-on-zio-iiop`)
    // WASM で書いたエージェントです
    .aggregate(`jade-wasm-common`, `jade-wasm`)
    .aggregate(`jade-on-pekko-wasm`, `jade-on-zio-wasm`)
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

// JADE に依存しない、Pekko の上のプラットフォームです。JADE はテストで相手役にするだけです
lazy val `jade-on-pekko` =
  lgplModule("jade-on-pekko")
    .dependsOn(`jade-common` % withTests)
    .settings(
      description := "A FIPA agent platform on Apache Pekko that interoperates with JADE.",
      libraryDependencies ++= Seq(
        "org.apache.pekko" %% "pekko-actor-typed" % pekkoVersion,
        "org.apache.pekko" %% "pekko-stream" % pekkoVersion,
        "org.apache.pekko" %% "pekko-http" % pekkoHttpVersion,
        // テストで Pekko の警告を出力します。出力先が無いと、警告は捨てられます
        "org.slf4j" % "slf4j-simple" % slf4jVersion % Test
      )
    )

// IIOP の MTP のうち、実行環境によらない部分です。ORB の依存を、IIOP を使う人だけに入れます
lazy val `jade-iiop-common` =
  lgplModule("jade-iiop-common")
    .enablePlugins(IdljPlugin)
    .dependsOn(`jade-common`)
    .settings(
      description := "FIPA IIOP message transport shared by jade-on-pekko-iiop and jade-on-zio-iiop.",
      libraryDependencies ++= glassfishCorba,
      // JADE の jar の FIPA.* とぶつからないように、生成する型のパッケージを移します。
      // 通信で使う型の名前は変わりません
      idljOptions := Seq(
        "-fall",
        "-oldImplBase",
        "-pkgPrefix",
        "FIPA",
        "io.github.kijuky.jade.iiop.common.wire"
      )
    )

// jade-on-pekko に足す IIOP の MTP です
lazy val `jade-on-pekko-iiop` =
  lgplModule("jade-on-pekko-iiop")
    .dependsOn(`jade-on-pekko` % withTests, `jade-iiop-common`)
    .settings(description := "FIPA IIOP message transport for jade-on-pekko.")

// JADE に依存しない、ZIO の上のプラットフォームです。コーデックは jade-common を Pekko 版と共有します
lazy val `jade-on-zio` =
  lgplModule("jade-on-zio")
    .dependsOn(`jade-common` % withTests)
    .settings(
      description := "A FIPA agent platform on ZIO that interoperates with JADE.",
      libraryDependencies += "dev.zio" %% "zio" % "2.1.28"
    )

// jade-on-zio に足す IIOP の MTP です
lazy val `jade-on-zio-iiop` =
  lgplModule("jade-on-zio-iiop")
    .dependsOn(`jade-on-zio` % withTests, `jade-iiop-common`)
    .settings(description := "FIPA IIOP message transport for jade-on-zio.")

// WASM で書いたエージェントのプロトコル (https://github.com/kijuky/jade/wiki/WASM-エージェントの移動プロトコル) と、移動の手順です。どの実行環境の実装からも使います
lazy val `jade-wasm-common` =
  lgplModule("jade-wasm-common")
    .dependsOn(`jade-common` % withTests)
    .settings(
      description := "Contract, sandbox and mobility protocol for WebAssembly agents shared by jade-wasm, jade-on-pekko-wasm and jade-on-zio-wasm.",
      libraryDependencies += "run.endive" % "runtime" % endiveVersion
    )

// JADE に足す、WASM のエージェントです。JADE 本体は変えません
lazy val `jade-wasm` =
  lgplModule("jade-wasm")
    .dependsOn(jade, `jade-wasm-common`)
    .settings(
      description := "WebAssembly agents that move between platforms, for JADE."
    )

// jade-on-pekko に足す、WASM のエージェントです
lazy val `jade-on-pekko-wasm` =
  lgplModule("jade-on-pekko-wasm")
    .dependsOn(`jade-on-pekko`, `jade-wasm-common`)
    .settings(
      description := "WebAssembly agents that move between platforms, for jade-on-pekko."
    )

// jade-on-zio に足す、WASM のエージェントです
lazy val `jade-on-zio-wasm` =
  lgplModule("jade-on-zio-wasm")
    .dependsOn(`jade-on-zio`, `jade-wasm-common`)
    .settings(
      description := "WebAssembly agents that move between platforms, for jade-on-zio."
    )

// オリジナルの JADE や IIOP との通信を確かめる結合テストです。`sbt it/test` で動かします。
// 別の JVM を起動して時間がかかるので、root には含めません
lazy val it =
  project
    .in(file("it"))
    .dependsOn(
      `jade-for-scala` % withTests,
      `jade-on-pekko` % withTests,
      `jade-on-pekko-iiop` % withTests,
      `jade-on-zio` % withTests,
      `jade-on-zio-iiop` % withTests,
      `jade-wasm-common` % "test->test",
      `jade-wasm`,
      `jade-on-pekko-wasm`,
      `jade-on-zio-wasm`
    )
    .settings(
      scala3Settings,
      name := "jade-it",
      OriginalTestSuite.integration,
      publish / skip := true
    )
