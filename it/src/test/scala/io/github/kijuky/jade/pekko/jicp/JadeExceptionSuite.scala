package io.github.kijuky.jade.pekko.jicp

import io.github.kijuky.jade.common.jicp.protocol.JadeException
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.model.LocalName
import jade.core.NameClashException
import jade.core.NotFoundException
import jade.security.JADESecurityException

import java.io.ByteArrayInputStream
import java.io.ObjectInputStream
import scala.util.Using

/** JADE に返す例外を、オリジナルの JADE のクラスで読めることを確かめます。 */
class JadeExceptionSuite extends munit.FunSuite {

  private def read(value: Value): AnyRef =
    value match {
      case Value.Serialized(data) =>
        Using.resource(ObjectInputStream(ByteArrayInputStream(data.toArray)))(
          _.readObject()
        )
      case other => fail(s"not an exception: $other")
    }

  test("権限の例外を、JADE の JADESecurityException として読める") {
    read(JadeException.security("not authorised")) match {
      case found: JADESecurityException =>
        assertEquals(found.getMessage, "not authorised")
      case other => fail(s"unexpected $other")
    }
  }

  test("名前の衝突と、対象が無い例外を、JADE の型で読める") {
    val clash = read(JadeException.nameClash(LocalName("echo")))
    val missing = read(JadeException.notFound("no agent"))

    assert(clash.isInstanceOf[NameClashException], clash)
    assert(missing.isInstanceOf[NotFoundException], missing)
  }
}
