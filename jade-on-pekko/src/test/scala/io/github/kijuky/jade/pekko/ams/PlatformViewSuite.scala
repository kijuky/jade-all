package io.github.kijuky.jade.pekko.ams

import io.github.kijuky.jade.common.Host
import io.github.kijuky.jade.common.acl.Expression
import io.github.kijuky.jade.common.ams.observation.PlatformView
import io.github.kijuky.jade.common.local.PlatformEvent
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.TransportAddress

import scala.collection.immutable.VectorMap

class PlatformViewSuite extends munit.FunSuite {

  private val empty =
    PlatformView(
      PlatformName("net"),
      Host("host"),
      Vector(ContainerName.Main),
      VectorMap.empty,
      Vector()
    )

  private def after(events: PlatformEvent*): (PlatformView, Seq[Expression]) =
    events.foldLeft[(PlatformView, Seq[Expression])]((empty, Nil))({
      case ((view, _), event) => view.apply(event)
    })

  // 通知のイベントの名前だけを取り出します
  private def names(news: Seq[Expression]): Seq[String] =
    news.map({
      case Expression.Group(
            Seq(_, _, Expression.Group(Expression.Atom(name) +: _))
          ) =>
        name
      case other => other.render
    })

  test("コンテナーを外すと、居たエージェントと一緒に消える") {
    val (view, news) =
      after(
        PlatformEvent.ContainerAdded(ContainerName("Container-1")),
        PlatformEvent.MtpAdded(
          TransportAddress("http://far/acc"),
          ContainerName("Container-1")
        ),
        PlatformEvent.AgentBorn(LocalName("a"), ContainerName("Container-1")),
        PlatformEvent.ContainerRemoved(ContainerName("Container-1"))
      )
    assertEquals(names(news), Seq("dead-agent", "removed-container"))
    assertEquals(view, empty)
  }

  test("知らないエージェントのイベントは、通知しない") {
    val (view, news) = after(PlatformEvent.AgentDead(LocalName("nobody")))
    assertEquals(news, Nil)
    assertEquals(view, empty)
  }
}
