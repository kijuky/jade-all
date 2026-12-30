package io.github.kijuky.jade.common.df

import io.github.kijuky.jade.common.df.federation.Federation
import io.github.kijuky.jade.common.df.federation.Iterations
import io.github.kijuky.jade.common.model.AclMessage

import java.time.Duration

/** DF が覚えていることです。 */
private[jade] final case class DfState(
    catalog: Catalog,
    federation: Federation,
    iterations: Iterations
)

/** 依頼を処理した結果です。`waiting` は、返事を待ち始めた会話と、その期限です。 */
private[jade] final case class Outcome(
    state: DfState,
    replies: Seq[AclMessage],
    waiting: Option[(String, Duration)]
)
