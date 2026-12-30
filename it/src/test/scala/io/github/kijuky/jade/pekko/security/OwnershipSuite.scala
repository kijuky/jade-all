package io.github.kijuky.jade.pekko.security

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.cluster.ContainerTools

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.util.Using

/** エージェントの所有者が、残らないことを確かめます。 */
class OwnershipSuite extends SecuredPlatform {

  // bob のコンテナーで `body` をした後、メインの所有者 (alice) が bob-x を起動します。
  // bob のもののままだと、judge に送れません
  private def assertLeavesNoOwner(
      body: (PekkoPlatform, PekkoPlatform) => Unit
  ): Unit = {
    Using.resource(secured)(main => {
      val got = LinkedBlockingQueue[AclMessage]()
      ContainerTools.await(main.spawn(LocalName("judge"), recorder(got)))
      Using.resource(join(main, bob))(member => body(main, member))
      TimeUnit.SECONDS.sleep(3)
      val message =
        AclMessage(
          Performative.Inform,
          Seq(main.agentId(LocalName("judge"))),
          "from x"
        )
      val replies = LinkedBlockingQueue[AclMessage]()
      ContainerTools.await(
        main.spawn(LocalName("bob-x"), sender(Seq(message), replies))
      )
      assertEquals(next(got).content, "from x")
    })
  }

  test("AMS への依頼で起動に失敗した名前は、依頼したユーザーのものにならない") {
    assertLeavesNoOwner((main, member) => {
      val replies = LinkedBlockingQueue[AclMessage]()
      val create =
        request(
          main,
          "((action (agent-identifier :name ams@net) (create-agent " +
            ":agent-name bob-x :class-name no.such.Agent " +
            ":container (container-ID :name Main-Container))))"
        )
      ContainerTools.await(
        member.spawn(LocalName("bob-1"), sender(Seq(create), replies))
      )
      assertEquals(next(replies).performative, Performative.Failure)
    })
  }

  test("外れたコンテナーのエージェントの所有者は、残らない") {
    assertLeavesNoOwner((_, member) => {
      ContainerTools.await(
        member.spawn(
          LocalName("bob-x"),
          recorder(LinkedBlockingQueue[AclMessage]())
        )
      )
      ()
    })
  }
}
