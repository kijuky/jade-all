package io.github.kijuky.jade.load

import java.time.Clock
import scala.annotation.tailrec
import scala.concurrent.duration.Duration

/** 起動して 1 往復して止めることを、エージェントとコンテナーで繰り返します。
  *
  * @param main 時間を決めて続けるときは、これが止まるまで繰り返します
  */
private[load] final class Churn(
    settings: LoadSettings,
    platform: LoadPlatform,
    main: Tally
) {
  val tally: Tally = Tally(Clock.systemUTC())
  private val agents = settings.number("churn")
  private val joins = settings.number("joins")

  def total: Int = agents + joins

  def run(): Unit = {
    (1 to agents).iterator
      .takeWhile(_ => !main.stopped)
      .foreach(number => {
        roundTrip(platform, s"churn-$number")
        platform.kill(s"churn-$number")
        if (settings.number("seconds") > 0) Thread.sleep(100)
      })
    (1 to joins).foreach(number => {
      val role = LoadPlatform.Role.Member
      val joined =
        LoadPlatform.start(settings.kind, role, settings.as(role).ports)
      roundTrip(joined, s"visitor-$number")
      joined.close()
    })
  }

  private def roundTrip(from: LoadPlatform, name: String): Unit = {
    val to = settings.sinkOf(settings.number("pairs"))
    val before = tally.settled
    from.spawn(name, Source(to, 1, 1, Duration.Zero, "", tally))
    await(before, tally.now)
  }

  @tailrec
  private def await(before: Long, at: Long): Unit =
    if (tally.settled == before && tally.now - at < Churn.Patience) {
      Thread.sleep(1)
      await(before, at)
    }
}

private object Churn {
  private val Patience = 30_000_000L
}
