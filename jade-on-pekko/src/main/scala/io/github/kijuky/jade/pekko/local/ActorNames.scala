package io.github.kijuky.jade.pekko.local

import io.github.kijuky.jade.common.model.LocalName
import org.apache.pekko.actor.typed.ActorRef

import java.net.URLDecoder
import java.net.URLEncoder
import java.nio.charset.StandardCharsets

/** エージェントの名前と、actor の名前を変換します。actor の名前に使えない文字は、URL エンコードで置き換えます。 */
private[pekko] object ActorNames {

  def of(localName: LocalName): String =
    URLEncoder.encode(localName, StandardCharsets.UTF_8)

  def agentName(actor: ActorRef[?]): LocalName =
    LocalName(URLDecoder.decode(actor.path.name, StandardCharsets.UTF_8))
}
