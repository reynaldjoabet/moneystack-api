package moneystack.http.request.portfolio

import moneystack.model.{FreeText, Title}
import moneystack.model.money.Bps

/**
  * A fee that is left out is 0.
  */
final case class CreateVenturePlatformRequest(
    name: Title,
    entryFeeBps: Option[Bps],
    managementFeeBps: Option[Bps],
    carryBps: Option[Bps],
    hurdleBps: Option[Bps],
    notes: Option[FreeText]
)
