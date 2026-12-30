package io.github.kijuky.jade.pekko.assembly

import io.github.kijuky.jade.common.model.TransportAddress

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** 相手の複数のアドレスへの送信です。 */
private[pekko] object Addresses {

  /** `addresses` を順に試します。どれにも送れなければ、最後の理由を返します。
    *
    * @param post 1 つのアドレスに送り、拒否されたら理由を返します
    */
  def firstDelivered(addresses: Seq[TransportAddress])(
      post: String => Future[Option[String]]
  )(using ExecutionContext): Future[Option[String]] =
    addresses match {
      case address +: rest =>
        Future
          .delegate(post(address))
          .recover(error => Some(s"cannot send to $address: $error"))
          .flatMap(_.fold(Future.successful(None))(problem => {
            if (rest.isEmpty) Future.successful(Some(problem))
            else firstDelivered(rest)(post)
          }))
      case _ => Future.successful(Some("no address to send to"))
    }
}
