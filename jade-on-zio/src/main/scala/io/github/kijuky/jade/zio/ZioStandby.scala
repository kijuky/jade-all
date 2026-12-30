package io.github.kijuky.jade.zio

import zio.IO
import zio.Promise

/** バックアップのメインコンテナーです。[[ZioPlatform.standby]] で作ります。
  *
  * 監視は、`standby` の `Scope` を閉じるとやめます。引き継いだ後のメインコンテナーも、その `Scope` で閉じます。
  */
final class ZioStandby private[zio] (taken: Promise[Throwable, ZioPlatform]) {

  /** 監視しているメインコンテナーが応答しなくなり、引き継ぐと、引き継いだメインコンテナーで完了します。 */
  def takenOver: IO[Throwable, ZioPlatform] =
    taken.await
}
