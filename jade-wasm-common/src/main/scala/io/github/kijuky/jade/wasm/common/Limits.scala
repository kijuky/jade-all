package io.github.kijuky.jade.wasm.common

import scala.concurrent.duration.*

/** モジュールと移動の上限です。
  *
  * @param instructions モジュールを 1 回呼ぶ間に動かす命令の数です。数え方は、移動プロトコルにあります
  * @param step モジュールを 1 回呼ぶ時間です。遅い環境で止まってしまわないように、`instructions` の方が先に効く長さにします
  * @param memoryPages 線形メモリの大きさです。1 ページは 64 KiB です
  * @param tables テーブルの大きさです
  * @param calls 呼び出しのスタックの大きさです
  * @param perCall 1 回の呼び出しで送れる量です。ログに出力できる量も、別に数えて、同じだけです
  * @param perMinute 1 分の間に送れる量です。ログに出力できる量も、同じです
  * @param codeSize 受け入れるモジュールの、バイト数です
  * @param dataSize 受け入れる状態の、バイト数です
  * @param residents 受け入れエージェントが動かしておくエージェントの数です
  * @param nap モジュールのタイマーの、最短の時間です。これより短く頼まれたら、ここまで延ばします
  * @param answer 移動の返事を待つ時間です。過ぎると、元の場所で続けます
  * @param resend 返事が来ない通知を、送り直す間隔です
  * @param forwarding 移動した後に、元の名前に届いたメッセージを転送する時間です
  */
final case class Limits(
    instructions: Long,
    step: FiniteDuration,
    memoryPages: Int,
    tables: TableLimit,
    calls: CallLimit,
    perCall: Quota,
    perMinute: Quota,
    codeSize: Long,
    dataSize: Long,
    residents: Int,
    nap: FiniteDuration,
    answer: FiniteDuration,
    resend: FiniteDuration,
    forwarding: FiniteDuration
)

/** テーブルの大きさです。
  *
  * @param count 1 つのモジュールのテーブルの数です
  * @param elements 1 つのテーブルの要素の数です
  */
final case class TableLimit(count: Int, elements: Int)

/** 呼び出しのスタックの大きさです。
  *
  * @param depth モジュールの関数の呼び出しが、入れ子になる深さです
  * @param values 呼び出し中のすべての関数の、引数、ローカル変数、計算の途中の値の数です
  */
final case class CallLimit(depth: Int, values: Int)

/** 送信やログの量です。
  *
  * @param count 数です。宛先が 2 つ以上あるメッセージは、宛先の数だけ送ったものとして数えます
  * @param bytes 大きさの合計です
  */
final case class Quota(count: Int, bytes: Long) {
  private[wasm] def +(other: Quota): Quota =
    Quota(count + other.count, bytes + other.bytes)

  private[wasm] def within(most: Quota): Boolean =
    count <= most.count && bytes <= most.bytes
}

object Limits {

  /** 1 回の呼び出しは 1 億の命令と 30 秒、メモリは 16 MiB、モジュールは 4 MiB、状態は 1 MiB までです。
    *
    * 命令の数の上限は、ふつうの環境では 1 秒ほどです。30 秒は、それより何倍も遅い環境のための備えです。
    *
    * 送信は、1 回の呼び出しで 100 通と 1 MiB、1 分で 1000 通と 10 MiB までです。タイマーは、短くても 100 ミリ秒です。
    */
  val standard: Limits =
    Limits(
      instructions = 100_000_000,
      step = 30.seconds,
      memoryPages = 256,
      tables = TableLimit(16, 100_000),
      calls = CallLimit(1000, 1_000_000),
      perCall = Quota(100, 1024L * 1024),
      perMinute = Quota(1000, 10L * 1024 * 1024),
      codeSize = 4L * 1024 * 1024,
      dataSize = 1024L * 1024,
      residents = 100,
      nap = 100.millis,
      answer = 30.seconds,
      resend = 5.seconds,
      forwarding = 10.minutes
    )
}
