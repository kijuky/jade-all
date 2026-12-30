package io.github.kijuky.jade.load

import io.github.kijuky.jade.common.model.AgentId

import java.util.concurrent.atomic.AtomicInteger
import scala.collection.concurrent.TrieMap
import scala.concurrent.duration.Duration
import scala.concurrent.duration.FiniteDuration

/** 番号を付けて `count` 件を送り、応答が番号の順に返るかを `tally` に数えます。
  *
  * @param window 応答を待たずに送る数です。応答が 1 件返るたびに、次の 1 件を送ります
  * @param padding メッセージに足す、意味の無い文字列です
  */
private[load] final class Source(
    to: AgentId,
    count: Int,
    window: Int,
    val pause: FiniteDuration,
    padding: String,
    tally: Tally
) extends LoadAgent {
  private val sent = AtomicInteger()
  private val seen = AtomicInteger(-1)

  def start(): Seq[LoadAgent.Outgoing] =
    next(window)

  def receive(message: LoadAgent.Incoming): Seq[LoadAgent.Outgoing] = {
    if (message.failed) tally.fail()
    else {
      message.content.split(' ').toSeq match {
        case Seq(order, number, startedAt) =>
          val previous = seen.getAndSet(number.toInt)
          val inOrder = order == Sink.InOrder && previous < number.toInt
          tally.answer(startedAt.toLong, inOrder)
        case _ => sys.error(s"unknown answer ${message.content}")
      }
    }
    next(1)
  }

  private def next(wanted: Int): Seq[LoadAgent.Outgoing] = {
    val from = sent.get()
    val until =
      if (tally.stopped) from
      else math.min(count.toLong, from.toLong + wanted).toInt
    sent.set(until)
    tally.sending(until - from)
    val at = tally.now
    (from until until).map(number => {
      LoadAgent.Outgoing(to, s"$number $at $padding")
    })
  }
}

/** [[Source]] に、届いた番号と、順番どおりかを返します。 */
private[load] final class Sink(val pause: FiniteDuration) extends LoadAgent {

  // 送る側ごとの、最後に届いた番号です。1 件だけ送って止まる相手は、残しません
  private val seen = TrieMap.empty[String, Int]

  def start(): Seq[LoadAgent.Outgoing] =
    Nil

  def receive(message: LoadAgent.Incoming): Seq[LoadAgent.Outgoing] =
    message.content.split(' ').toSeq match {
      case number +: startedAt +: _ if !message.failed =>
        val previous = seen.getOrElse(message.from.name, -1)
        if (number.toInt > 0) seen.put(message.from.name, number.toInt)
        val order =
          if (previous < number.toInt) Sink.InOrder else Sink.Disordered
        Seq(LoadAgent.Outgoing(message.from, s"$order $number $startedAt"))
      case _ => Nil
    }
}

private[load] object Sink {
  val InOrder: String = "ok"
  val Disordered: String = "disordered"

  def fast: Sink = Sink(Duration.Zero)
}
