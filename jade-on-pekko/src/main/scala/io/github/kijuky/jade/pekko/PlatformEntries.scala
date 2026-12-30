package io.github.kijuky.jade.pekko

import io.github.kijuky.jade.pekko.assembly.Scopes

/** 渡された `ActorSystem` の上にコンテナーを作るエントリーポイントです。[[PekkoPlatform.on]] で作ります。 */
final class PlatformEntries private[pekko] (
    private[pekko] override val scopes: Scopes
) extends PlatformStarts
    with PlatformJoins
