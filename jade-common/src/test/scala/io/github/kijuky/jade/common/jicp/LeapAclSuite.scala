package io.github.kijuky.jade.common.jicp

import io.github.kijuky.jade.common.jicp.codec.LeapAcl
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.TransportAddress

class LeapAclSuite extends munit.FunSuite {

  test("宛先とアドレスが多くても読める") {
    val addresses = Seq.tabulate(100000)(i => s"http://host/$i")
    val message =
      AclMessage(Performative.Inform).copy(
        sender =
          Some(AgentId("sender@p", addresses.map(TransportAddress.apply))),
        receivers = Seq.tabulate(100000)(i => AgentId(s"$i@p"))
      )
    val bits = LeapAcl.message.encode(message).require

    val read = LeapAcl.message.decodeValue(bits).require

    assertEquals(read, message)
  }

  test("ユーザー定義の項目が 63 個を超えると、送らずに失敗する") {
    val parameters = Seq.tabulate(64)(i => s"k$i" -> "v").toMap
    val message =
      AclMessage(Performative.Inform).copy(userParameters = parameters)

    assert(LeapAcl.message.encode(message).isFailure)
  }
}
