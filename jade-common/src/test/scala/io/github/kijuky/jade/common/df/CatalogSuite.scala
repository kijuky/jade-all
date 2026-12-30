package io.github.kijuky.jade.common.df

import io.github.kijuky.jade.common.model.AgentId

import java.time.Clock
import java.time.Instant
import java.time.ZoneOffset

class CatalogSuite extends munit.FunSuite {
  private val now = Instant.parse("2030-01-01T00:00:00Z")
  private given Clock = Clock.fixed(now, ZoneOffset.UTC)

  private val agent = AgentId("a@net")

  private def registered(until: Instant): Catalog =
    Catalog()
      .register(
        "a",
        AgentDescription(Some(agent)).copy(leaseTime = Some(until))
      )
      .fold(sys.error, { case (catalog, _) => catalog })

  test("期限の切れた登録は、登録し直せる") {
    val again = AgentDescription(Some(agent))
    assert(registered(now.minusSeconds(1)).register("a", again).isRight)
    assertEquals(
      registered(now.plusSeconds(1)).register("a", again),
      Left("already-registered")
    )
  }
}
