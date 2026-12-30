package io.github.kijuky.jade.common.df

import io.github.kijuky.jade.common.acl.Expression

import java.time.Instant

class DescriptionCodecSuite extends munit.FunSuite {

  test("説明の全部の項目を、型を保って読み書きする") {
    val description =
      AgentDescription(
        None,
        Seq(
          Service(
            "full",
            "everything",
            "me",
            Seq("fipa-request"),
            Seq("fipa-sl"),
            Seq("weather"),
            Seq(Property("size", 5L), Property("code", "007"))
          )
        )
      ).copy(
        ontologies = Seq("top"),
        leaseTime = Some(Instant.parse("2030-01-02T03:04:05.006Z"))
      )
    val written = DescriptionCodec.write(description).render

    assertEquals(
      Expression.parse(written).map(DescriptionCodec.read),
      Right(description)
    )
  }
}
