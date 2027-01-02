package moneystack.http.response.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.{FreeText, Title}
import moneystack.model.money.{Bps, CurrencyCode}
import moneystack.model.portfolio.{
  AltAsset,
  AltAssetId,
  AltAssetKind,
  DepreciationPace,
  VehicleClass
}

/**
  * An [[AltAsset]] without its owner, who is always the caller.
  */
final case class AltAssetResponse(
    id: AltAssetId,
    kind: AltAssetKind,
    name: Title,
    currency: CurrencyCode,
    purchasePrice: BigDecimal,
    purchaseDate: LocalDate,
    ownershipBps: Bps,
    acquisitionCosts: BigDecimal,
    vehicleClass: Option[VehicleClass],
    pace: Option[DepreciationPace],
    notes: Option[FreeText],
    active: Boolean,
    createdAt: Instant
)

object AltAssetResponse {

  def from(altAsset: AltAsset): AltAssetResponse = AltAssetResponse(
    id = altAsset.id,
    kind = altAsset.kind,
    name = altAsset.name,
    currency = altAsset.currency,
    purchasePrice = altAsset.purchasePrice,
    purchaseDate = altAsset.purchaseDate,
    ownershipBps = altAsset.ownershipBps,
    acquisitionCosts = altAsset.acquisitionCosts,
    vehicleClass = altAsset.vehicleClass,
    pace = altAsset.pace,
    notes = altAsset.notes,
    active = altAsset.active,
    createdAt = altAsset.createdAt
  )

}
