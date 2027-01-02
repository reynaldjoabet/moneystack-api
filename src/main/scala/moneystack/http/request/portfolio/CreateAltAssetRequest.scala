package moneystack.http.request.portfolio

import java.time.LocalDate

import moneystack.model.{FreeText, Title}
import moneystack.model.money.{Bps, CurrencyCode}
import moneystack.model.portfolio.*

final case class CreateAltAssetRequest(
    kind: AltAssetKind,
    name: Title,
    currency: CurrencyCode,
    purchasePrice: BigDecimal,
    purchaseDate: LocalDate,
    ownershipBps: Option[Bps],
    acquisitionCosts: Option[BigDecimal],
    vehicleClass: Option[VehicleClass],
    pace: Option[DepreciationPace],
    notes: Option[FreeText]
) {

  def toNewAltAsset: NewAltAsset = NewAltAsset(
    kind = kind,
    name = name,
    currency = currency,
    purchasePrice = purchasePrice,
    purchaseDate = purchaseDate,
    ownershipBps = ownershipBps,
    acquisitionCosts = acquisitionCosts,
    vehicleClass = vehicleClass,
    pace = pace,
    notes = notes
  )

}
