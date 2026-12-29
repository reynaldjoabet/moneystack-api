package moneystack.model.portfolio

import java.time.Instant

import moneystack.model.{FreeText, Title}
import moneystack.model.money.Bps
import resourceserver.model.jose.Subject

/**
  * Whom one invests through, such as a syndicate or a fund manager. Its fees are what a new deal
  * starts with; a deal keeps its own.
  */
final case class VenturePlatform(
    id: VenturePlatformId,
    ownerId: Subject,
    name: Title,
    entryFeeBps: Bps,
    managementFeeBps: Bps,
    carryBps: Bps,
    hurdleBps: Bps,
    notes: Option[FreeText],
    createdAt: Instant
)
