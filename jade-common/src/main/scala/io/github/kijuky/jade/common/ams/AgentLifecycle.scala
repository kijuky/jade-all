package io.github.kijuky.jade.common.ams

import io.github.kijuky.jade.common.concurrent.Conditions.*
import io.github.kijuky.jade.common.local.AgentControl
import io.github.kijuky.jade.common.local.ContainerAdmin
import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.ClassName
import io.github.kijuky.jade.common.model.ContainerName
import io.github.kijuky.jade.common.model.LocalName
import io.github.kijuky.jade.common.security.Guard

import scala.concurrent.ExecutionContext
import scala.concurrent.Future

/** エージェントとコンテナーの起動、停止、中断、移動です。ロケーションに合わせて、手元で実行するか、相手に送ります。 */
private[jade] final class AgentLifecycle(
    placement: AgentPlacement,
    control: Future[AgentControl],
    origins: Origins,
    guard: Option[Guard]
)(using ExecutionContext) {
  def create(
      container: ContainerName,
      name: LocalName,
      className: ClassName,
      arguments: Seq[String]
  ): Future[Boolean] = {
    val created =
      if (container == placement.main) {
        control
          .flatMap(_.create(name, className, arguments))
          .map(_ => true)
      } else {
        placement.elsewhere(
          _.create(container, placement.id(name), className, arguments)
        )
      }
    // 起動できず、同じ名前のエージェントも居なければ、依頼で付けた所有者を消します
    def release() =
      placement.containerOf(name).map(where => {
        if (where.isEmpty) guard.foreach(_.died(name))
      })
    val settled =
      created
        .recoverWith(error => release().flatMap(_ => Future.failed(error)))
        .flatMap(done => {
          if (done) Future.successful(done) else release().map(_ => done)
        })
    settled.map(done => {
      if (done) origins.record(name, className, arguments)
      done
    })
  }

  def kill(name: LocalName): Future[Boolean] =
    onContainerOf(name)(_.kill(name), _.kill(_))

  /** 動いているエージェントを止めるか、再開します。 */
  def changeState(name: LocalName, suspended: Boolean): Future[Boolean] =
    onContainerOf(name)(
      if (suspended) _.suspend(name) else _.resume(name),
      if (suspended) _.suspend(_) else _.resume(_)
    )

  def exit(container: ContainerName): Future[Boolean] =
    if (container == placement.main) shutdown()
    else placement.elsewhere(_.exit(container))

  // ほかのコンテナーを終了させてから、自分を閉じます
  def shutdown(): Future[Boolean] =
    placement.containers
      .flatMap(all => {
        Future.traverse(all.filterNot(_.name == placement.main))(found => {
          placement.elsewhere(_.exit(found.name))
        })
      })
      .flatMap(_ => control)
      .map(local => {
        local.shutdown()
        true
      })

  def relocate(
      agent: Option[AgentId],
      to: ContainerName,
      newName: Option[LocalName]
  ): Future[Boolean] =
    agent.fold(Future.successful(false))(moving => {
      origins
        .get(moving.localName)
        .fold(migrate(placement.id(moving.localName), to, newName))(
          recreate(moving.localName, to, newName, _)
        )
    })

  // JADE のエージェントは、JADE のコンテナーが、状態を保ったまま移します
  private def migrate(
      agent: AgentId,
      to: ContainerName,
      newName: Option[LocalName]
  ): Future[Boolean] =
    placement.elsewhere(others => {
      newName.fold(others.move(agent, to))(others.copy(agent, to, _))
    })

  // Pekko のエージェントは、移し先で作り直します。作れなければ、元の場所に戻します
  private def recreate(
      name: LocalName,
      to: ContainerName,
      newName: Option[LocalName],
      origin: Origins.Origin
  ): Future[Boolean] = {
    def make(container: ContainerName, as: LocalName) =
      create(container, LocalName(as), origin.className, origin.arguments)
        .recover(_ => false)
    placement.containerOf(name).flatMap(
      _.fold(Future.successful(false))(from => {
        newName.fold(
          if (from.name == to) Future.successful(true)
          else {
            val present = placement.containers.map(_.exists(_.name == to))
            // 移し先に作れなければ、元の場所に作り直して false にします
            def restore() = make(from.name, name).map(_ => false)
            present && kill(name) && (make(to, name) || restore())
          }
        )(make(to, _))
      })
    )
  }

  private def onContainerOf(name: LocalName)(
      here: AgentControl => Future[Boolean],
      there: (ContainerAdmin, AgentId) => Future[Boolean]
  ): Future[Boolean] =
    placement.containerOf(name).flatMap(
      _.fold(Future.successful(false))(found => {
        if (found.name == placement.main) control.flatMap(here)
        else placement.elsewhere(there(_, placement.id(name)))
      })
    )
}
