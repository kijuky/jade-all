package io.github.kijuky.jade.pekko.security

import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.common.security.crypto.Algorithms
import io.github.kijuky.jade.common.security.crypto.Protection
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.security.KeyPairGenerator
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.util.Using

/** ほかのプラットフォームの送信者の署名を確かめます。 */
class ForeignSignatureSuite extends ProtectionTools {

  // 通知を受けたら `message` を送ります。鍵を登録してから送らせるためです
  private def onDemand(message: AclMessage): PekkoAgent =
    PekkoAgent(context => {
      Behaviors.receiveMessage[AclMessage](_ => {
        context.send(message, both)
        Behaviors.same
      })
    })

  private def trigger(
      platform: PekkoPlatform,
      name: String,
      to: AgentId
  ): Unit = {
    val go = AclMessage(Performative.Inform, Seq(to), "go")
    val quiet = LinkedBlockingQueue[AclMessage]()
    ContainerTools.await(
      platform.spawn(LocalName(name), sender(go, Protection.none, quiet))
    )
    ()
  }

  // near の sender が、far の receiver に暗号化して署名したものを送れるようにします
  private def between(register: (PekkoPlatform, AgentId) => Unit)(
      check: (
          PekkoPlatform,
          PekkoPlatform,
          AgentId,
          LinkedBlockingQueue[AclMessage]
      ) => Unit
  ): Unit =
    Using.resource(
      ContainerTools.await(PekkoPlatform.start(PlatformName("near"), Port.Any))
    )(near => {
      Using.resource(
        ContainerTools.await(PekkoPlatform.start(PlatformName("far"), Port.Any))
      )(far => {
        register(far, near.agentId(LocalName("sender")))
        ContainerTools.await(near.useKeys(Algorithms.standard))
        ContainerTools.await(far.useKeys(Algorithms.standard))
        val got = LinkedBlockingQueue[AclMessage]()
        val to =
          ContainerTools.await(far.spawn(LocalName("receiver"), recorder(got)))
        val from =
          ContainerTools.await(
            near.spawn(LocalName("sender"), onDemand(secret(to)))
          )
        near.trust(
          to,
          far.publicKey(LocalName("receiver")).getOrElse(fail("no key"))
        )
        check(near, far, from, got)
      })
    })

  test("ほかのプラットフォームの相手は、信頼する公開鍵を登録して確かめる") {
    between((_, _) => ())((near, far, from, got) => {
      // JADE-S と同じく、鍵を登録していない送信者の署名は、付いている鍵で確かめて、確かめられていない印で届けます
      trigger(near, "first", from)
      val first = next(got)
      assertEquals(Protection.signed(first), true)
      assertEquals(Protection.signer(first), None)
      assertEquals(
        Protection.signerKey(first),
        near.publicKey(LocalName("sender"))
      )
      // 違う鍵を登録した送信者のものは、届きません
      far.trust(
        from,
        far.publicKey(LocalName("receiver")).getOrElse(fail("no key"))
      )
      trigger(near, "second", from)
      assertEquals(Option(got.poll(3, TimeUnit.SECONDS)), None)
      far.trust(
        from,
        Protection.signerKey(first).getOrElse(fail("not signed"))
      )
      trigger(near, "third", from)
      verifyReceived(next(got), "sender@near", true)
    })
  }

  test("useKeys より前に登録した鍵も、使う") {
    val wrong = KeyPairGenerator.getInstance("RSA").generateKeyPair()
    between((far, sender) => far.trust(sender, wrong.getPublic))(
      (near, _, from, got) => {
        trigger(near, "first", from)
        assertEquals(Option(got.poll(3, TimeUnit.SECONDS)), None)
      }
    )
  }
}
