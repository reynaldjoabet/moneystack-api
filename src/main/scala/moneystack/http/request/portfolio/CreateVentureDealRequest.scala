package moneystack.http.request.portfolio

import java.time.LocalDate

import moneystack.model.{FreeText, Title}
import moneystack.model.money.{Bps, CurrencyCode}
import moneystack.model.portfolio.*

/**
  * What is left out of the fees comes from the platform, and is 0 without one.
  *
  * @param entryFee
  *   as an amount, which wins over `entryFeeBps`
  */
final case class CreateVentureDealRequest(
    platformId: Option[VenturePlatformId],
    name: Title,
    structure: VentureStructure,
    targetCompany: Option[Title],
    currency: CurrencyCode,
    principal: BigDecimal,
    entryFee: Option[BigDecimal],
    entryFeeBps: Option[Bps],
    investmentDate: LocalDate,
    expectedExit: Option[LocalDate],
    managementFeeBps: Option[Bps],
    carryBps: Option[Bps],
    hurdleBps: Option[Bps],
    notes: Option[FreeText]
) {

  def toNewVentureDeal: NewVentureDeal = NewVentureDeal(
    platformId = platformId,
    name = name,
    structure = structure,
    targetCompany = targetCompany,
    currency = currency,
    principal = principal,
    entryFee = entryFee,
    entryFeeBps = entryFeeBps,
    investmentDate = investmentDate,
    expectedExit = expectedExit,
    managementFeeBps = managementFeeBps,
    carryBps = carryBps,
    hurdleBps = hurdleBps,
    notes = notes
  )

}
