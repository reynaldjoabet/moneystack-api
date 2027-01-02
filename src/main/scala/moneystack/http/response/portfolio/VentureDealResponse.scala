package moneystack.http.response.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.{FreeText, Title}
import moneystack.model.money.{Bps, CurrencyCode}
import moneystack.model.portfolio.{VentureDeal, VentureDealId, VenturePlatformId, VentureStructure}

/**
  * A [[VentureDeal]] without its owner, who is always the caller.
  */
final case class VentureDealResponse(
    id: VentureDealId,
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

object VentureDealResponse {

  def from(ventureDeal: VentureDeal): VentureDealResponse = VentureDealResponse(
    id = ventureDeal.id,
    platformId = ventureDeal.platformId,
    name = ventureDeal.name,
    structure = ventureDeal.structure,
    targetCompany = ventureDeal.targetCompany,
    currency = ventureDeal.currency,
    principal = ventureDeal.principal,
    entryFee = ventureDeal.entryFee,
    investmentDate = ventureDeal.investmentDate,
    expectedExit = ventureDeal.expectedExit,
    managementFeeBps = ventureDeal.managementFeeBps,
    carryBps = ventureDeal.carryBps,
    hurdleBps = ventureDeal.hurdleBps,
    notes = ventureDeal.notes,
    createdAt = ventureDeal.createdAt
  )

}
