package io.github.kijuky.jade.common.http

import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.TransportAddress

import java.nio.charset.StandardCharsets
import java.time.Instant

class EnvelopeSuite extends munit.FunSuite {

  test("XML の記号を含む値は、書いて読むと元に戻る") {
    val id =
      AgentId("a<b>&\"c\"@net", Seq(TransportAddress("http://h/acc?x=1&y=<2>")))
    val envelope =
      Envelope(
        Seq(id),
        Some(id),
        StandardCharsets.UTF_8,
        Seq(("\"<&>", "<t>", Array[Byte](1)))
      )
    val written = envelope.encode("fipa.acl<&>", 1, Instant.EPOCH)
    val read =
      Envelope
        .decode(written.getBytes(StandardCharsets.UTF_8))
        .getOrElse(fail("cannot read the envelope"))
    assertEquals(read.to, envelope.to)
    assertEquals(read.from, envelope.from)
    assertEquals(
      read.properties.map((name, kind, value) => (name, kind, value.toSeq)),
      envelope.properties.map((name, kind, value) => (name, kind, value.toSeq))
    )
  }
}
