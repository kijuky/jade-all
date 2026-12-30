package io.github.kijuky.jade.pekko.interop.agents

import io.github.kijuky.jade.scaladsl.*
import io.github.kijuky.jade.scaladsl.Performative as JadePerformative
import jade.core.AID

import scala.concurrent.duration.*

/** 頼まれると答えます。`sleep` と頼まれると、自分を中断して、しばらくして再開します。 */
private val jadeState: ScalaAgent =
  ScalaAgent {
    // 中断している間は、この通知も止まります
    every(500.millis) {
      val judge = AID("judge", AID.ISLOCALNAME)
      send(Message(JadePerformative.Inform, Seq(judge), "tick"))
    }
    answer { case message @ JadePerformative.Request(content) =>
      if (content == "sleep") self.doSuspend()
      message.reply(JadePerformative.Inform, s"state:$content")
    }
  }

class JadeStateAgent extends JadeAgent(jadeState)
