// バージョンは Git のタグから決まります (sbt-ci-release)。タグ v2.0.0 なら 2.0.0 です。
inThisBuild(
  List(
    organization := "io.github.kijuky",
    organizationName := "kijuky",
    // ビルドに使った取得先を、公開する POM に載せません
    pomIncludeRepository := { _ => false },
    homepage := Some(uri("https://github.com/kijuky/jade")),
    licenses := Seq(
      License(
        "Apache-2.0",
        uri("https://www.apache.org/licenses/LICENSE-2.0.txt")
      )
    ),
    developers := List(
      Developer("kijuky", "kijuky", "", uri("https://github.com/kijuky"))
    ),
    scmInfo := Some(
      ScmInfo(
        uri("https://github.com/kijuky/jade"),
        "scm:git:https://github.com/kijuky/jade.git"
      )
    )
  )
)
