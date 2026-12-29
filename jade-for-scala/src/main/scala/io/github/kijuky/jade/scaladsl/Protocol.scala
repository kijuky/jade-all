package io.github.kijuky.jade.scaladsl

import jade.domain.FIPANames.InteractionProtocol as Fipa

/** FIPA の対話プロトコルです。 */
enum Protocol(val fipaName: String) {
  case Brokering extends Protocol(Fipa.FIPA_BROKERING)
  case ContractNet extends Protocol(Fipa.FIPA_CONTRACT_NET)
  case DutchAuction extends Protocol(Fipa.FIPA_DUTCH_AUCTION)
  case EnglishAuction extends Protocol(Fipa.FIPA_ENGLISH_AUCTION)
  case IteratedContractNet extends Protocol(Fipa.FIPA_ITERATED_CONTRACT_NET)
  case IteratedRequest extends Protocol(Fipa.ITERATED_FIPA_REQUEST)
  case Propose extends Protocol(Fipa.FIPA_PROPOSE)
  case Query extends Protocol(Fipa.FIPA_QUERY)
  case Recruiting extends Protocol(Fipa.FIPA_RECRUITING)
  case Request extends Protocol(Fipa.FIPA_REQUEST)
  case RequestWhen extends Protocol(Fipa.FIPA_REQUEST_WHEN)
  case Subscribe extends Protocol(Fipa.FIPA_SUBSCRIBE)
}

object Protocol {
  def of(fipaName: String): Option[Protocol] =
    values.find(_.fipaName == fipaName)
}
