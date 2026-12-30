package io.github.kijuky.jade.pekko

import java.time.Clock

/** テストで使う時計です。 */
object TestClock {
  given testClock: Clock = Clock.systemUTC()
}
