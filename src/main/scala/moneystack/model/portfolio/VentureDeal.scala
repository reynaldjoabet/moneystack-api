package moneystack.model.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.{FreeText, Title}
import moneystack.model.money.{Bps, CurrencyCode}
import resourceserver.model.jose.Subject

/**
  * A private investment without a market price: a share in a fund, or in one startup through a
  * syndicate. It starts with `principal` and `entryFee` paid on `investmentDate`.
  *
  * @param carryBps
  *   the part of the profit that the manager takes
  * @param hurdleBps
  *   what the investor earns in a year before the manager takes a part
  * @param managementFeeBps
  *   for the record, like `expectedExit`: nothing is calculated with them
  */
final case class VentureDeal(
    id: VentureDealId,
    ownerId: Subject,
    platformId: Option[VenturePlatformId],
    name: Title,
    structure: VentureStructure,
    targetCompany: Option[Title],
    currency: CurrencyCode,
    principal: BigDecimal,
    entryFee: BigDecimal,
    investmentDate: LocalDate,
    expectedExit: Option[LocalDate],
    managementFeeBps: Bps,
    carryBps: Bps,
    hurdleBps: Bps,
    notes: Option[FreeText],
    createdAt: Instant
)
