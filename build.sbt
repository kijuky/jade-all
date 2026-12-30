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

lazy val root =
  project
    .in(file("."))
    .aggregate(jade)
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
