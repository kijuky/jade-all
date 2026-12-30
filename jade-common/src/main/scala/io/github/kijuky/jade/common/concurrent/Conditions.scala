package io.github.kijuky.jade.common.concurrent

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** 非同期の真偽値を、`Boolean` と同じように短絡して繋ぎます。 */
private[jade] object Conditions {
  extension (first: Future[Boolean]) {

    /** 前が `true` のときだけ、後を実行します。 */
    def &&(second: => Future[Boolean]): Future[Boolean] =
      first.flatMap(done => {
        if (done) second else Future.successful(false)
      })(using ExecutionContext.parasitic)

    /** 前が `false` のときだけ、後を実行します。 */
    def ||(second: => Future[Boolean]): Future[Boolean] =
      first.flatMap(done => {
        if (done) Future.successful(true) else second
      })(using ExecutionContext.parasitic)
  }
}
