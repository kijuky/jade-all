package io.github.kijuky.jade.common.ams.observation

import io.github.kijuky.jade.common.ams.AgentPlacement
import io.github.kijuky.jade.common.local.Observation
import io.github.kijuky.jade.common.model.AgentId

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** 監視ツール（sniffer と introspector）の依頼です。 */
private[jade] final class AgentObserving(
    placement: AgentPlacement,
    introspection: Introspection
)(using ExecutionContext) {

  // 居ないエージェントは、何もせずに受け付けます。ツールは、起動してから改めて依頼します
  def observe(
      kind: Observation,
      on: Boolean,
      tool: Option[AgentId],
      targets: Seq[AgentId]
  ): Future[Boolean] =
    tool.fold(Future.successful(false))(observer => {
      Future
        .traverse(targets)(target => {
          placement
            .containerOf(target.localName)
            .flatMap(
              _.fold(Future.unit)(found => {
                if (found.name == placement.main) {
                  introspection.observe(kind, observer, target, on)
                  Future.unit
                } else {
                  placement
                    .elsewhere(
                      _.observe(found.name, kind, observer, target, on)
                    )
                    .map(_ => ())
                }
              })
            )
        })
        .map(_ => true)
    })
}
