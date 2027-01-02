package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.{FreeText, Title}
import moneystack.model.money.{Bps, CurrencyCode}

final case class NewAltAsset(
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
)
