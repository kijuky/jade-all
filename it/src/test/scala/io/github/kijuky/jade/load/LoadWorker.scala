package io.github.kijuky.jade.load

import scala.annotation.tailrec
import scala.io.StdIn
import scala.util.Try

/** 1 つのコンテナーを動かすプロセスです。`role=Main` が送る側で、受ける側のプロセスを起動して、結果を書きます。
  *
  * 1 つの JVM に 1 つのコンテナーなので、メモリやスレッドの数を、コンテナーごとに比べられます。
  */
object LoadWorker {

  def main(arguments: Array[String]): Unit = {
    // JADE や Pekko のスレッドが残っていても終わります
    val sound = Try(work(LoadSettings.parse(arguments.toSeq)))
    sound.failed.foreach(_.printStackTrace())
    Runtime.getRuntime.halt(if (sound.getOrElse(false)) 0 else 1)
  }

  private def work(settings: LoadSettings): Boolean = {
    val platform =
      LoadPlatform.start(settings.kind, settings.role, settings.ports)
    if (settings.role == LoadPlatform.Role.Main) lead(settings, platform)
    else {
      spawnSinks(settings, platform)
      LoadProcess.report("ready")
      answer(platform)
      true
    }
  }

  // 送る側に聞かれるたびに答え、入力が閉じると終わります
  @tailrec
  private def answer(platform: LoadPlatform): Unit =
    if (Option(StdIn.readLine()).isDefined) {
      LoadProcess.report(format(Usage.of(platform)))
      answer(platform)
    }

  private def lead(settings: LoadSettings, platform: LoadPlatform): Boolean = {
    val others =
      settings.others.map(role => {
        role -> LoadProcess.start(settings.as(role))
      })
    others.foreach((_, process) => process.next())
    def usage(label: String): Unit = {
      LoadProcess.report(s"$label Main ${format(Usage.of(platform))}")
      others.foreach((role, process) => {
        LoadProcess.report(s"$label $role ${process.ask("usage")}")
      })
    }
    usage("before")
    spawnSinks(settings, platform)
    val sound = LoadRun(settings, platform, usage).run()
    // 止めたエージェントの後片づけと、外れたコンテナーの監視が終わるのを待ちます
    Thread.sleep(15_000)
    usage("after")
    others.foreach((_, process) => process.close())
    sound
  }

  private def spawnSinks(
      settings: LoadSettings,
      platform: LoadPlatform
  ): Unit = {
    // 最後の 1 つは、起動と停止を繰り返すエージェントの相手です
    (0 to settings.number("pairs"))
      .filter(index => settings.placeOf(index) == settings.role)
      .foreach(index => {
        val sink = if (index == 0) Sink(settings.millis("slow")) else Sink.fast
        platform.spawn(settings.sinkOf(index).localName, sink)
      })
  }

  def format(values: Map[String, String]): String =
    values.toSeq.sorted.map((name, value) => s"$name=$value").mkString(" ")
}
