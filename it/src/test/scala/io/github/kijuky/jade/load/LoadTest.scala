package io.github.kijuky.jade.load

import io.github.kijuky.jade.pekko.cluster.ContainerTools

import scala.util.Using

/** 負荷テストです。`it/test` では動きません。CI では、短くしたものを `load.yml` で動かします。
  *
  * `sbt "it/Test/runMain io.github.kijuky.jade.load.LoadTest zio,pekko,jade local,container,http"` のように、
  * プラットフォームと [[LoadTest.scenarios]] の名前を渡します。その後に `count=100` のように渡すと、条件を変えられます。
  *
  * 届かないメッセージや、順番の乱れがあれば、全部の条件を動かしてから、失敗で終わります。
  *
  * 速さを比べるときは、1 つずつ、1 分ほど空けて動かします。閉じた接続の後始末（TIME_WAIT）が残っていると、次の測定が遅くなります。
  */
object LoadTest {

  /** 名前と条件です。条件の意味は [[LoadSettings]] にあります。 */
  val scenarios: Seq[(String, String)] =
    Seq(
      "local" -> "path=local pairs=100 window=8 count=2000 size=100",
      "container" -> "path=container pairs=100 window=8 count=50 size=100",
      "http" -> "path=http pairs=100 window=8 count=50 size=100",
      "many" -> "path=local pairs=1000 window=1 count=100 size=100",
      "crowd" -> "path=local pairs=20000 window=1 count=10 size=100",
      "flood" -> "path=local pairs=1 window=40000 count=40000 size=100",
      "slow" -> "path=container pairs=50 window=8 count=200 slow=20",
      "ghosts" -> "path=http pairs=50 window=4 count=100 ghosts=3000",
      "churn" -> "path=container churn=1000",
      "joins" -> "path=local joins=30",
      "soak" -> "path=mixed pairs=60 window=1 pace=500 size=1000 churn=1000000 seconds=3600"
    )

  def main(arguments: Array[String]): Unit =
    arguments.toSeq match {
      case kinds +: names +: changes =>
        val unknown =
          names.split(',').toSeq.diff(scenarios.map((name, _) => name))
        if (unknown.nonEmpty) sys.error(s"unknown scenarios: $unknown")
        val failures =
          for {
            (name, conditions) <- scenarios
            if names.split(',').contains(name)
            kind <- kinds.split(',')
            if !run(name, kind, conditions.split(' ').toSeq ++ changes)
          } yield s"$name $kind"
        if (failures.nonEmpty)
          sys.error(failures.mkString("failed: ", ", ", ""))
      case _ => sys.error("give the platforms and the scenarios")
    }

  private def run(
      name: String,
      kind: String,
      conditions: Seq[String]
  ): Boolean = {
    val ports =
      Seq("containers", "http", "far", "others").map(port => {
        s"$port=${ContainerTools.freePort}"
      })
    val settings =
      LoadSettings.parse((s"kind=$kind" +: ports) ++ conditions)
    Using.resource(LoadProcess.start(settings))(worker => {
      worker.output.foreach(line => println(s"$name $kind $line"))
      worker.succeeded
    })
  }
}
