package io.github.kijuky.jade.pekko.jicp.frontend

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.Security
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.pekko.FrontEnds
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import io.github.kijuky.jade.pekko.interop.JadeProcesses
import io.github.kijuky.jade.pekko.interop.JadeTlsDispatcher
import io.github.kijuky.jade.pekko.security.TestCertificates

import java.util.concurrent.TimeUnit
import scala.util.Using

/** FrontEnd の中断と再開、再接続、TLS を、実際の `jade.MicroBoot` で確かめます。 */
class FrontEndReconnectSuite extends FrontEndTools {

  test("中断と再開が、どちらの側からでも FrontEnd のエージェントに伝わる") {
    withFrontEnds(Security.none)((main, got, frontEnds) => {
      val front = microBoot(frontEnds.port, stateAgent)
      Using.resource(JadeProcesses.jadeResource(front))(_ => {
        awaitContent(got, "tick")

        // メインコンテナーの側から中断して、再開します
        send(main, "stop", modify(main, "state", "suspended"))
        assertQuiet(got)
        send(main, "go", modify(main, "state", "active"))
        awaitContent(got, "tick")

        // FrontEnd のエージェントが自分で中断し、メインコンテナーの側から再開します
        val to = main.agentId(LocalName("state"))
        send(
          main,
          "sleeper",
          AclMessage(Performative.Request, Seq(to), "sleep")
        )
        assertQuiet(got)
        send(main, "wake", modify(main, "state", "active"))
        awaitContent(got, "tick")
      })
    })
  }

  test("BackEnd を失った FrontEnd が、再接続してエージェントを通知し直す") {
    withJudge((main, got) => {
      def serve(port: Port) =
        ContainerTools.await(
          FrontEnds
            .serve(
              Endpoint.loopback(ContainerTools.joinPort(main)),
              Endpoint.loopback(port)
            )
        )
      val first = serve(Port.Any)
      val front = microBoot(first.port, stateAgent)
      Using.resource(JadeProcesses.jadeResource(front))(_ => {
        awaitContent(got, "tick")
        // エンドポイントごと閉じると、コンテナーは無くなります
        first.close()
        TimeUnit.SECONDS.sleep(3)
        Using.resource(serve(first.port))(_ => {
          got.clear()
          awaitContent(got, "tick")
          askState(main)
          awaitContent(got, "state:hello")
        })
      })
    })
  }

  test("証明書を確かめる TLS で、FrontEnd が接続する") {
    val file = TestCertificates.keyStore
    val security = Security(None, Some(TestCertificates.context(file)), true)
    val properties =
      Seq("keyStore", "trustStore").flatMap(kind => {
        Seq(
          s"-Djavax.net.ssl.$kind=$file",
          s"-Djavax.net.ssl.${kind}Password=${TestCertificates.password}"
        )
      })
    withFrontEnds(security)((main, got, frontEnds) => {
      val dispatcher =
        Seq("-connection-manager", classOf[JadeTlsDispatcher].getName)
      val front =
        microBoot(properties, frontEnds.port, dispatcher ++ stateAgent)
      Using.resource(JadeProcesses.jadeResource(front))(_ => {
        awaitContent(got, "tick")
        askState(main)
        awaitContent(got, "state:hello")
      })
    })
  }
}
