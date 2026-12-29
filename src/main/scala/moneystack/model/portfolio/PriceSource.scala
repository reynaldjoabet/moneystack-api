package moneystack.model.portfolio

import java.time.{Instant, LocalDate}

/**
  * Where the prices of an asset are loaded from every day.
  *
  * @param since
  *   the first day to load
  * @param checkedAt
  *   the last try. None before the first one
  * @param loadedUntil
  *   the newest day that was loaded
  * @param problem
  *   why the last try failed, or None if it did not
  */
final case class PriceSource(
    assetId: AssetId,
    provider: PriceProvider,
    providerSymbol: ProviderSymbol,
    since: LocalDate,
    checkedAt: Option[Instant],
    loadedUntil: Option[LocalDate],
    problem: Option[PriceProblem]
)
