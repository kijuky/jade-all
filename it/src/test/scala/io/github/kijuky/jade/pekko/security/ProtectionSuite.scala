package io.github.kijuky.jade.pekko.security

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.security.crypto.Algorithms
import io.github.kijuky.jade.common.security.crypto.Protection
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools

import java.util.concurrent.LinkedBlockingQueue
import scala.util.Try
import scala.util.Using

/** 署名と暗号化をして送り、受け取る側で確かめます。 */
class ProtectionSuite extends ProtectionTools {

  // 鍵を使うメインコンテナーに、コンテナーを 1 つ参加させます
  private def joined(
      check: (PekkoPlatform, PekkoPlatform) => Unit
  ): Unit =
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("net"), port = Port.Any)
      )
    )(main => {
      ContainerTools.await(main.useKeys(Algorithms.standard))
      Using.resource(
        ContainerTools.await(
          PekkoPlatform.join(Endpoint.loopback(ContainerTools.joinPort(main)))
        )
      )(check(main, _))
    })

  test("1 つのコンテナーで、署名して暗号化する") {
    Using.resource(
      ContainerTools.await(PekkoPlatform.start(PlatformName("one"), Port.Any))
    )(platform => {
      ContainerTools.await(platform.useKeys(Algorithms.standard))
      val got = LinkedBlockingQueue[AclMessage]()
      val replies = LinkedBlockingQueue[AclMessage]()
      val to =
        ContainerTools.await(
          platform.spawn(LocalName("receiver"), recorder(got))
        )
      ContainerTools.await(
        platform.spawn(LocalName("sender"), sender(secret(to), both, replies))
      )
      verifyReceived(next(got), "sender@one", true)
    })
  }

  test("コンテナーをまたいで、署名だけと、署名して暗号化する") {
    joined((main, member) => {
      ContainerTools.await(member.useKeys(Algorithms.standard))
      val got = LinkedBlockingQueue[AclMessage]()
      val replies = LinkedBlockingQueue[AclMessage]()
      val there =
        ContainerTools.await(member.spawn(LocalName("there"), recorder(got)))
      val here =
        ContainerTools.await(main.spawn(LocalName("here"), recorder(got)))
      ContainerTools.await(
        main.spawn(LocalName("first"), sender(secret(there), both, replies))
      )
      verifyReceived(next(got), "first@net", true)
      val signed = Protection(true, false)
      ContainerTools.await(
        member.spawn(
          LocalName("second"),
          sender(secret(here), signed, replies)
        )
      )
      verifyReceived(next(got), "second@net", false)
    })
  }

  test("鍵の証明に失敗したエージェントの名前は、使い直せる") {
    joined((_, member) => {
      // 鍵の長さが足りないので、エージェントの鍵の組を作れません
      val broken = Algorithms.standard.copy(asymmetricKeySize = 1)
      ContainerTools.await(member.useKeys(broken))
      val got = LinkedBlockingQueue[AclMessage]()
      def spawn() =
        ContainerTools.await(member.spawn(LocalName("late"), recorder(got)))
      assert(Try(spawn()).isFailure)
      ContainerTools.await(member.useKeys(Algorithms.standard))
      assertEquals(spawn().name, "late@net")
    })
  }

  test("鍵の無い相手には暗号化できず、AMS が失敗を返す") {
    Using.resource(
      ContainerTools.await(PekkoPlatform.start(PlatformName("one"), Port.Any))
    )(platform => {
      ContainerTools.await(platform.useKeys(Algorithms.standard))
      val replies = LinkedBlockingQueue[AclMessage]()
      val nobody = platform.agentId(LocalName("nobody"))
      ContainerTools.await(
        platform.spawn(
          LocalName("sender"),
          sender(secret(nobody), both, replies)
        )
      )
      assertEquals(next(replies).performative, Performative.Failure)
    })
  }

  test("自分で付けた署名の印は、取り除く") {
    Using.resource(
      ContainerTools.await(PekkoPlatform.start(PlatformName("one"), Port.Any))
    )(platform => {
      val got = LinkedBlockingQueue[AclMessage]()
      val replies = LinkedBlockingQueue[AclMessage]()
      val to =
        ContainerTools.await(
          platform.spawn(LocalName("receiver"), recorder(got))
        )
      val forged =
        secret(to).copy(userParameters = Map("JADE-signed-by" -> "ams@one"))
      ContainerTools.await(
        platform.spawn(
          LocalName("sender"),
          sender(forged, Protection.none, replies)
        )
      )
      assertEquals(Protection.signer(next(got)), None)
    })
  }
}
