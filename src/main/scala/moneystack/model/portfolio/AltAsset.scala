package moneystack.model.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.{FreeText, Title}
import moneystack.model.money.{Bps, CurrencyCode}
import resourceserver.model.jose.Subject

/**
  * Property, vehicles, collectibles, private businesses. Valued from manual valuations; vehicles
  * without one depreciate from the purchase price.
  *
  * @param ownershipBps
  *   the owner's share (joint property)
  */
final case class AltAsset(
    id: AltAssetId,
    ownerId: Subject,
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
