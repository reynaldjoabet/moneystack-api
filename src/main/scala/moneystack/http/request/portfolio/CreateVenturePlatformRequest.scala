package moneystack.http.request.portfolio

import moneystack.model.{FreeText, Title}
import moneystack.model.money.Bps
import moneystack.model.portfolio.NewVenturePlatform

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
) {

  def toNewVenturePlatform: NewVenturePlatform = NewVenturePlatform(
    name = name,
    entryFeeBps = entryFeeBps,
    managementFeeBps = managementFeeBps,
    carryBps = carryBps,
    hurdleBps = hurdleBps,
    notes = notes
  )

}
