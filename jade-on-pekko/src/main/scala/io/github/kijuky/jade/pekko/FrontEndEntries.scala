package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.pekko.assembly.Scopes

/** 渡された `ActorSystem` の上で FrontEnd を受け付けるエントリーポイントです。[[FrontEnds.on]] で作ります。 */
final class FrontEndEntries private[pekko] (
    private[pekko] override val scopes: Scopes
) extends FrontEndServing
