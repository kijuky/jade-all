package io.github.kijuky.jade.pekko.jicp

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.jicp.protocol.Command
import io.github.kijuky.jade.common.jicp.protocol.PlatformCommand
import io.github.kijuky.jade.common.jicp.protocol.Value
import io.github.kijuky.jade.common.model.NodeId
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.model.UserName
import io.github.kijuky.jade.common.security.Credentials
import io.github.kijuky.jade.common.security.Login
import io.github.kijuky.jade.common.security.Policy
import io.github.kijuky.jade.common.security.Realm
import io.github.kijuky.jade.common.security.Transport
import io.github.kijuky.jade.pekko.FrontEnds
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.assembly.Scope
import io.github.kijuky.jade.pekko.assembly.Scopes
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.jicp.codec.JicpTransport
import io.github.kijuky.jade.pekko.security.TestCertificates

import scala.concurrent.Future
import scala.util.Try
import scala.util.Using

class MutualTlsSuite extends munit.FunSuite {
  private val authenticator
      : io.github.kijuky.jade.common.security.Authenticator =
    _ => true
  private val alice = Credentials(UserName("alice"), "secret")
  private val realm = Realm(authenticator, alice, Policy.unrestricted)
  private val login = Login(alice, Policy.unrestricted)

  private lazy val mutual = {
    val context = TestCertificates.context(TestCertificates.keyStore)
    Security(None, Some(context), true)
  }

  private def main(security: Security, permissions: Realm) =
    PekkoPlatform.main(
      PlatformName("net"),
      Endpoint.loopback(Port.Any),
      Port.Any,
      100,
      security,
      permissions
    )

  private def join(to: PekkoPlatform, security: Security) =
    PekkoPlatform.join(
      Endpoint.loopback(ContainerTools.joinPort(to)),
      Endpoint.loopback(Port.Any),
      Port.Any,
      security,
      login
    )

  test("権限を使うメインは、指定が無ければ相互 TLS でないと起動しない") {
    assert(Try(ContainerTools.await(main(Security.none, realm))).isFailure)
    val oneWay = Security(None, mutual.containers, false)
    assert(Try(ContainerTools.await(main(oneWay, realm))).isFailure)
  }

  test("権限を使う参加は、指定が無ければ相互 TLS でないとできない") {
    val open = realm.copy(transport = Transport.Unprotected)
    Using.resource(ContainerTools.await(main(Security.none, open)))(started => {
      assert(Try(ContainerTools.await(join(started, Security.none))).isFailure)
    })
  }

  test("権限を使う分割コンテナーのエンドポイントは、指定が無ければ相互 TLS でないと開かない") {
    val here = Endpoint.loopback(Port.Any)
    assert(
      Try(
        ContainerTools.await(FrontEnds.serve(here, here, Security.none, login))
      ).isFailure
    )
  }

  test("相互 TLS では、参加でき、証明書の無い相手のコマンドは届かない") {
    Using.resource(ContainerTools.await(main(mutual, realm)))(started => {
      Using.resource(ContainerTools.await(join(started, mutual)))(member => {
        assertEquals(member.name, "net")
      })
      val scope = Scopes.owned.open("stranger")
      given Scope = scope
      try {
        val here = Endpoint.loopback(Port.Any)
        val stranger =
          ContainerTools.await(
            JicpTransport.bind(here, Security.none, scope.system.log.warn)(
              _ => {
                Future.successful(Command.ok(Value.Null))
              }
            )
          )
        val ask =
          Command(
            PlatformCommand.GetPlatformName.code,
            NodeId.Platform,
            Seq.empty[Value]
          )
        val to = Endpoint.loopback(ContainerTools.joinPort(started))
        assert(Try(ContainerTools.await(stranger.call(to, ask))).isFailure)
        ContainerTools.await(stranger.close())
      } finally scope.close()
    })
  }
}
