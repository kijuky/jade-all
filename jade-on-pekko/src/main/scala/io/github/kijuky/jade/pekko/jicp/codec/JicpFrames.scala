package io.github.kijuky.jade.pekko.jicp.codec

import io.github.kijuky.jade.common.jicp.codec.JicpPacket
import org.apache.pekko.NotUsed
import org.apache.pekko.stream.scaladsl.Flow
import org.apache.pekko.util.ByteString
import scodec.bits.BitVector
import scodec.bits.ByteVector

/** TCP で届くバイト列を、JICP の枠に区切ります。 */
private[jicp] val framing: Flow[ByteString, JicpPacket, NotUsed] =
  Flow[ByteString]
    .statefulMap(() => BitVector.empty)(
      (rest, chunk) => JicpPacket.feed(rest, ByteVector.view(chunk.toArray)),
      _ => None
    )
    .mapConcat(identity)

extension (packet: JicpPacket) {

  /** 送るバイト列にします。 */
  private[jicp] def frame: ByteString =
    ByteString(packet.encode.toArray)
}
