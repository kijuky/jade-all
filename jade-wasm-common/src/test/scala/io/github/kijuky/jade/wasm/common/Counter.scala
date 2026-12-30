package io.github.kijuky.jade.wasm.common

import scodec.bits.ByteVector

import scala.util.Using

/** テストで動かす、数えるエージェントです。元のソースと作り方は `src/test/wasm` にあります。 */
private[jade] object Counter {
  val code: AgentCode =
    AgentCode(
      "example.Counter",
      "1",
      Using.resource(getClass.getResourceAsStream("/counter.wasm"))(stream => {
        ByteVector.view(stream.readAllBytes())
      }),
      Seq(
        Need.required(Permission.sendToAnyone),
        Need.optional(Permission.moveAnywhere)
      )
    )

  /** 要るものを、すべて使わせます。 */
  val permissions: Seq[Permission] = code.needs.map(_.permission)
}
