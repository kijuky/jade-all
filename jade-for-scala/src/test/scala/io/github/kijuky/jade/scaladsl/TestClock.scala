package io.github.kijuky.jade.scaladsl

import java.time.Clock

/** テストで使う時計です。 */
object TestClock {
  given testClock: Clock = Clock.systemUTC()
}
