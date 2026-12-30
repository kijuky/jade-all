package io.github.kijuky.jade.pekko.df

import io.github.kijuky.jade.common.Endpoint
import io.github.kijuky.jade.common.Port
import io.github.kijuky.jade.common.df.AgentDescription
import io.github.kijuky.jade.common.df.DfCodec
import io.github.kijuky.jade.common.df.Operation
import io.github.kijuky.jade.common.df.Service
import io.github.kijuky.jade.common.model.AclMessage
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.model.Performative
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.pekko.PekkoAgent
import io.github.kijuky.jade.pekko.PekkoPlatform
import io.github.kijuky.jade.pekko.TestClock.given
import io.github.kijuky.jade.pekko.cluster.ContainerTools
import org.apache.pekko.actor.typed.scaladsl.Behaviors

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.util.Using

class DirectoryFacilitatorSuite extends munit.FunSuite {

  test("登録したサービスを検索でき、解除すると見つからない") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("df-test"), port = Port.Any)
      )
    )(platform => {
      val replies = LinkedBlockingQueue[AclMessage]()
      val df = platform.agentId(LocalName("df"))
      val own =
        AgentDescription(
          Some(platform.agentId(LocalName("client"))),
          Seq(Service("weather", "today's weather"))
        )
      val wanted = AgentDescription(None, Seq(Service("weather")))
      val other = AgentDescription(None, Seq(Service("news")))
      ContainerTools.await(
        platform.spawn(
          LocalName("client"),
          PekkoAgent(context => {
            Seq(
              Operation.Register -> own,
              Operation.Search -> wanted,
              Operation.Search -> other,
              Operation.Deregister -> own,
              Operation.Search -> wanted
            ).foreach((operation, description) => {
              context.send(DfCodec.message(df, operation, description))
            })
            Behaviors.receiveMessage[AclMessage](message => {
              replies.put(message)
              Behaviors.same
            })
          })
        )
      )

      def next(): AclMessage = replies.poll(10, TimeUnit.SECONDS)
      def found(): Seq[AgentDescription] =
        DfCodec.readResult(next().content).fold(sys.error, identity)

      assertEquals(next().performative, Performative.Inform)
      assertEquals(found().flatMap(_.services), own.services)
      assertEquals(found(), Nil)
      assertEquals(next().performative, Performative.Inform)
      assertEquals(found(), Nil)
    })
  }

  test("解釈できない依頼には not-understood を返す") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(PlatformName("df-test"), port = Port.Any)
      )
    )(platform => {
      val replies = LinkedBlockingQueue[AclMessage]()
      ContainerTools.await(
        platform.spawn(
          LocalName("client"),
          PekkoAgent(context => {
            context.send(
              AclMessage(
                performative = Performative.Request,
                receivers = Seq(platform.agentId(LocalName("df"))),
                content = "(hello)"
              )
            )
            Behaviors.receiveMessage[AclMessage](message => {
              replies.put(message)
              Behaviors.same
            })
          })
        )
      )

      assertEquals(
        replies.poll(10, TimeUnit.SECONDS).performative,
        Performative.NotUnderstood
      )
    })
  }

  test("検索の件数は、指定が無ければ 1 件、指定があっても上限までになる") {
    Using.resource(
      ContainerTools.await(
        PekkoPlatform.main(
          PlatformName("df-limit"),
          Endpoint.loopback(Port.Any),
          Port.Any,
          2
        )
      )
    )(platform => {
      val replies = LinkedBlockingQueue[AclMessage]()
      val df = platform.agentId(LocalName("df"))
      def described(name: String) =
        AgentDescription(
          Some(platform.agentId(LocalName(name))),
          Seq(Service("weather"))
        )
      val search =
        DfCodec.message(
          df,
          Operation.Search,
          AgentDescription(None, Seq(Service("weather")))
        )
      val constraints = " (search-constraints :max-results -1)"
      def limited(replacement: String) =
        search.copy(content =
          search.content.replace(constraints, replacement)
        )
      ContainerTools.await(
        platform.spawn(
          LocalName("client"),
          PekkoAgent(context => {
            Seq("a", "b", "c").foreach(name => {
              context.send(
                DfCodec.message(df, Operation.Register, described(name))
              )
            })
            Seq(
              search,
              limited(""),
              limited(" (search-constraints :max-results 5)"),
              limited(" (search-constraints :max-results 0)")
            ).foreach(context.send)
            Behaviors.receiveMessage[AclMessage](message => {
              replies.put(message)
              Behaviors.same
            })
          })
        )
      )

      def next(): AclMessage = replies.poll(10, TimeUnit.SECONDS)
      (1 to 3).foreach(_ => next())
      val counts =
        (1 to 4).map(_ => {
          DfCodec.readResult(next().content).fold(sys.error, _.size)
        })

      assertEquals(counts, Seq(2, 1, 2, 0))
    })
  }
}
