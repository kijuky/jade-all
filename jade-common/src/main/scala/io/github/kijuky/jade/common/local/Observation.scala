package io.github.kijuky.jade.common.local

/** エージェントの観測の種類です。Sniffer は通信だけを、Introspector は状態の変化も見ます。 */
private[jade] enum Observation {
  case Sniff, Debug
}
