package moneystack.http.response.portfolio

import java.time.Instant

import moneystack.model.{FreeText, Title}
import moneystack.model.money.Bps
import moneystack.model.portfolio.{VenturePlatform, VenturePlatformId}

/**
  * A [[VenturePlatform]] without its owner, who is always the caller.
  */
final case class VenturePlatformResponse(
    id: VenturePlatformId,
    name: Title,
    entryFeeBps: Bps,
    managementFeeBps: Bps,
    carryBps: Bps,
    hurdleBps: Bps,
    notes: Option[FreeText],
    createdAt: Instant
)

object VenturePlatformResponse {

  def from(venturePlatform: VenturePlatform): VenturePlatformResponse = VenturePlatformResponse(
    id = venturePlatform.id,
    name = venturePlatform.name,
    entryFeeBps = venturePlatform.entryFeeBps,
    managementFeeBps = venturePlatform.managementFeeBps,
    carryBps = venturePlatform.carryBps,
    hurdleBps = venturePlatform.hurdleBps,
    notes = venturePlatform.notes,
    createdAt = venturePlatform.createdAt
  )

}
