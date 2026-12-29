package moneystack.model.portfolio

import java.util.UUID

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*

// ---------- Identifiers ----------

type InvestmentAccountId = InvestmentAccountId.T
object InvestmentAccountId extends RefinedType[UUID, Pure] {

  given CanEqual[T, T] = CanEqual.derived
}

type AssetId = AssetId.T
object AssetId extends RefinedType[UUID, Pure] {

  given CanEqual[T, T] = CanEqual.derived
}

type PriceAlertId = PriceAlertId.T
object PriceAlertId extends RefinedType[UUID, Pure] {

  given CanEqual[T, T] = CanEqual.derived
}

type ActivityId = ActivityId.T
object ActivityId extends RefinedType[UUID, Pure] {

  given CanEqual[T, T] = CanEqual.derived
}

type TargetId = TargetId.T
object TargetId extends RefinedType[UUID, Pure] {

  given CanEqual[T, T] = CanEqual.derived
}

type LimitId = LimitId.T
object LimitId extends RefinedType[UUID, Pure] {

  given CanEqual[T, T] = CanEqual.derived
}

type GoalId = GoalId.T
object GoalId extends RefinedType[UUID, Pure] {

  given CanEqual[T, T] = CanEqual.derived
}

type AltAssetId = AltAssetId.T
object AltAssetId extends RefinedType[UUID, Pure] {

  given CanEqual[T, T] = CanEqual.derived
}

type LiabilityId = LiabilityId.T
object LiabilityId extends RefinedType[UUID, Pure] {

  given CanEqual[T, T] = CanEqual.derived
}

type LoanPaymentId = LoanPaymentId.T
object LoanPaymentId extends RefinedType[UUID, Pure] {

  given CanEqual[T, T] = CanEqual.derived
}

type VenturePlatformId = VenturePlatformId.T
object VenturePlatformId extends RefinedType[UUID, Pure] {

  given CanEqual[T, T] = CanEqual.derived
}

type VentureDealId = VentureDealId.T
object VentureDealId extends RefinedType[UUID, Pure] {

  given CanEqual[T, T] = CanEqual.derived
}

type VentureEventId = VentureEventId.T
object VentureEventId extends RefinedType[UUID, Pure] {

  given CanEqual[T, T] = CanEqual.derived
}

// ---------- Scalars ----------

/**
  * Ticker or provider symbol: `AAPL`, `VWCE.DE`, `BTC-USD`, `^GSPC`.
  */
type SymbolConstraint = Match["^[A-Za-z0-9.\\-:^=_/]{1,32}$"]
type Symbol           = Symbol.T
object Symbol extends RefinedSubtype[String, SymbolConstraint] {

  given CanEqual[T, T] = CanEqual.derived
}

/**
  * What a [[PriceProvider]] calls an asset: `VOD.L`, `^GSPC`, or `bitcoin`. It becomes part of an
  * address, so it can't have a slash or start with a dot.
  */
type ProviderSymbolConstraint = Match["^[A-Za-z0-9^][A-Za-z0-9.\\-:^=_]{0,99}$"]
type ProviderSymbol           = ProviderSymbol.T
object ProviderSymbol extends RefinedSubtype[String, ProviderSymbolConstraint] {

  given CanEqual[T, T] = CanEqual.derived
}

/**
  * Taxonomy key: `asset_class`, `sector`, `region`, or a custom one.
  */
type TaxonomyConstraint = Match["^[a-z][a-z0-9_]{0,31}$"]
type Taxonomy           = Taxonomy.T
object Taxonomy extends RefinedType[String, TaxonomyConstraint] {

  given CanEqual[T, T] = CanEqual.derived

  val AssetClass: Taxonomy = Taxonomy("asset_class")
  val Sector: Taxonomy     = Taxonomy("sector")
  val Region: Taxonomy     = Taxonomy("region")

}

/**
  * Amounts in answers are rounded to cents, half to even.
  */
def money(x: BigDecimal): BigDecimal = x.setScale(2, BigDecimal.RoundingMode.HALF_EVEN)
