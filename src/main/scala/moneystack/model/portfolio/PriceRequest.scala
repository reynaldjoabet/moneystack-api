package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode

/**
  * The prices that a run of the job asks for once, even if many users have added the same asset.
  *
  * @param from
  *   the first day that one of these assets needs
  */
final case class PriceRequest(
    provider: PriceProvider,
    providerSymbol: ProviderSymbol,
    currency: CurrencyCode,
    from: LocalDate
)
