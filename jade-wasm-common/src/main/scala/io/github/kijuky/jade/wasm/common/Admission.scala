package io.github.kijuky.jade.wasm.common

import io.github.kijuky.jade.common.model.AgentId
import io.github.kijuky.jade.common.model.PlatformName
import io.github.kijuky.jade.wasm.common.mobility.Reason

import java.util.Locale

/** 移動してくるエージェントを、どこの、どのモジュールなら受け入れ、何を使わせるかです。 */
final class Admission private (
    allowed: Map[(String, CodeHash), Seq[Permission]]
) {

  /** `platform` から来る、`code` のモジュールを受け入れます。使わせるのは、宣言のうち `permissions` にあるものだけです。 */
  def allow(
      platform: PlatformName,
      code: CodeHash,
      permissions: Permission*
  ): Admission =
    new Admission(
      allowed.updated(Admission.key(platform) -> code, permissions)
    )

  /** 宣言された `needs` のうち、使わせるものです。宣言に無いものは、許していても渡しません。
    *
    * @param sender 移動元です。このホストで起動したものなら `None` で、宣言されたものをすべて渡します
    */
  private[wasm] def granted(
      sender: Option[AgentId],
      code: CodeHash,
      needs: Seq[Need]
  ): Either[Reason, Seq[Permission]] =
    sender.fold[Either[Reason, Seq[Permission]]](
      Right(needs.map(_.permission))
    )(from => {
      for {
        mine <- permissions(from, code).toRight(Reason.NotAllowed)
        (covered, others) =
          needs.partition(need => mine.exists(_.covers(need.permission)))
        _ <- Either.cond(!others.exists(_.required), (), Reason.NotPermitted)
      } yield covered.map(_.permission)
    })

  /** 受け入れなければ `None` です。 */
  private def permissions(
      sender: AgentId,
      code: CodeHash
  ): Option[Seq[Permission]] =
    sender.platformName.flatMap(platform => {
      allowed.get(Admission.key(platform) -> code)
    })
}

object Admission {

  /** すべて拒否します。ここに `allow` で足していきます。 */
  val none: Admission = new Admission(Map.empty)

  private def key(platform: PlatformName): String =
    platform.toLowerCase(Locale.ROOT)
}
