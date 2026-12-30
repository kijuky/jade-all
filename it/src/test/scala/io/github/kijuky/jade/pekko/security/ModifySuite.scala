package io.github.kijuky.jade.pekko.security

import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.security.Policy
import io.github.kijuky.jade.common.security.Realm
import io.github.kijuky.jade.common.security.Transport
import io.github.kijuky.jade.pekko.cluster.ContainerTools

import java.util.concurrent.LinkedBlockingQueue
import scala.util.Using

/** AMS の `modify` は、説明を変える権限が無ければ、状態も変えません。 */
class ModifySuite extends SecuredPlatform {

  // 中断はできて、説明の変更はできないユーザーです
  private val suspendOnly = {
    def grant(permission: String, actions: String) =
      s"permission jade.security.$permission \"\", \"$actions\";"
    val permissions =
      Seq(
        grant("AgentPermission", "create,suspend,resume"),
        grant("PlatformPermission", "create"),
        grant("ContainerPermission", "create"),
        grant("AMSPermission", "register,deregister"),
        grant("MessagePermission", "send-to")
      )
    Policy
      .parse(
        s"grant principal jade.security.Name \"alice\" { ${permissions.mkString} };"
      )
      .fold(sys.error, identity)
  }

  test("説明を変える権限が無ければ、modify で中断もできない") {
    val checked =
      Realm(
        realm.authenticator,
        realm.owner,
        suspendOnly,
        Transport.Unprotected
      )
    Using.resource(started(checked))(main => {
      val got = LinkedBlockingQueue[AclMessage]()
      val replies = LinkedBlockingQueue[AclMessage]()
      ContainerTools.await(main.spawn(LocalName("victim"), recorder(got)))
      val modify =
        request(
          main,
          "((action (agent-identifier :name ams@net) (modify " +
            "(ams-agent-description :name (agent-identifier :name victim@net) " +
            ":state suspended))))"
        ).copy(ontology = "FIPA-Agent-Management")
      ContainerTools.await(
        main.spawn(LocalName("asker"), sender(Seq(modify), replies))
      )
      assert(next(replies).content.contains("unauthorised"))
      ContainerTools.await(
        main.spawn(
          LocalName("greeter"),
          sender(greetings(main, "victim"), LinkedBlockingQueue())
        )
      )
      assertEquals(next(got).content, "victim")
    })
  }
}
