package io.github.kijuky.jade.load

import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress

import java.net.ServerSocket
import java.net.Socket
import java.time.Clock
import java.util.concurrent.ConcurrentLinkedQueue
import scala.annotation.tailrec
import scala.concurrent.duration.Duration

/** 条件のとおりに負荷をかけ、全部の応答が返るまで待って、結果を書きます。
  *
  * @param usage 渡した見出しで、残っているものの数を書きます
  */
private[load] final class LoadRun(
    settings: LoadSettings,
    platform: LoadPlatform,
    usage: String => Unit
) {
  // これだけの間、1 件も進まなければ、残りは届かなかったとみなします
  private val Patience = 40_000_000L

  private val tally = Tally(Clock.systemUTC())
  private val pairs = settings.number("pairs")
  private val seconds = settings.number("seconds")

  /** 届かないメッセージや、順番の乱れが無かったかどうかを返します。応答しない相手に送った分は含めません。 */
  def run(): Boolean = {
    val startedAt = tally.now
    val ghosts = haunt()
    val churn = Churn(settings, platform, tally)
    val churning = Thread.startVirtualThread(() => churn.run())
    (0 until pairs).foreach(index => {
      platform.spawn(s"source-$index", source(index))
    })
    if (seconds > 0) sample(startedAt, 1)
    if (seconds > 0) tally.stop()
    settle(tally.settled, tally.now)
    churning.join()
    val elapsed = (tally.now - startedAt) / 1e6
    val rate = f"${tally.settled / elapsed}%.0f"
    if (pairs > 0)
      result("result", tally, Map("seconds" -> f"$elapsed%.1f", "rate" -> rate))
    if (churn.total > 0) result("churn", churn.tally, Map.empty)
    ghosts.foreach(result("ghosts", _, Map.empty))
    (0 until pairs).foreach(index => platform.kill(s"source-$index"))
    tally.sound && churn.tally.sound
  }

  private def result(
      label: String,
      found: Tally,
      extra: Map[String, String]
  ): Unit =
    LoadProcess.report(s"$label ${LoadWorker.format(found.report ++ extra)}")

  private def source(index: Int): Source =
    Source(
      settings.sinkOf(index),
      if (seconds > 0) Int.MaxValue else settings.number("count"),
      settings.number("window"),
      settings.millis("pace"),
      "x" * settings.number("size"),
      tally
    )

  // 30 秒ごとに、残っているものの数を書きます
  @tailrec
  private def sample(startedAt: Long, number: Int): Unit = {
    val at = startedAt + number * LoadRun.SampleMicros
    val end = startedAt + seconds * 1_000_000L
    val wait = math.min(at, end) - tally.now
    if (wait > 0) Thread.sleep(wait / 1000)
    if (at < end) {
      usage(s"sample-${number * LoadRun.SampleMicros / 1_000_000}s")
      sample(startedAt, number + 1)
    }
  }

  @tailrec
  private def settle(settled: Long, at: Long): Unit = {
    val total = pairs.toLong * settings.number("count")
    val done =
      tally.missing == 0 && (tally.stopped || tally.settled >= total)
    if (!done && tally.now - at < Patience) {
      Thread.sleep(5)
      val current = tally.settled
      if (current == settled) settle(settled, at)
      else settle(current, tally.now)
    }
  }

  // 接続は受けるが、何も応答しない相手に、続けて送ります
  private def haunt(): Option[Tally] =
    Option.when(settings.number("ghosts") > 0)({
      val server = ServerSocket(0)
      val held = ConcurrentLinkedQueue[Socket]()
      Thread.startVirtualThread(() => {
        Iterator.continually(server.accept()).foreach(held.add)
      })
      val address =
        TransportAddress(s"http://127.0.0.1:${server.getLocalPort}/acc")
      val count = settings.number("ghosts")
      val found = Tally(Clock.systemUTC())
      platform.spawn(
        "haunted",
        Source(
          AgentId("ghost@nowhere", Seq(address)),
          count,
          count,
          Duration.Zero,
          "",
          found
        )
      )
      found
    })
}

private[load] object LoadRun {
  private val SampleMicros = 30_000_000L
}
