package moneystack.model.portfolio

import java.time.LocalDate

/**
  * @param since
  *   the first day to load. None for the last year
  */
final case class SetPriceSource(
    provider: PriceProvider,
    symbol: ProviderSymbol,
    since: Option[LocalDate]
)
