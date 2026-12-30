package io.github.kijuky.jade.pekko.assembly

import org.apache.pekko.actor.ClassicActorSystemProvider
import org.apache.pekko.actor.typed.ActorSystem
import org.apache.pekko.actor.typed.scaladsl.Behaviors
import org.apache.pekko.actor.typed.scaladsl.adapter.*

/** [[Scope]] の作り方です。自分で `ActorSystem` を作るか、渡されたものを使います。 */
private[pekko] final class Scopes private (
    external: Option[ActorSystem[?]]
) {

  /** @param name 自分で `ActorSystem` を作る場合の名前です */
  def open(name: String): Scope =
    external.fold(Scope(ActorSystem[Nothing](Behaviors.empty, name), true))(
      Scope(_, false)
    )
}

private[pekko] object Scopes {
  val owned: Scopes = Scopes(None)

  def on(system: ClassicActorSystemProvider): Scopes =
    Scopes(Some(system.classicSystem.toTyped))
}
