package moneystack.http.request.portfolio

import java.time.LocalDate

import moneystack.model.portfolio.*

/**
  * @param since
  *   the first day to load. None for the last year
  */
final case class SetPriceSourceRequest(
    provider: PriceProvider,
    symbol: ProviderSymbol,
    since: Option[LocalDate]
) {

  def toPriceSourceInput: PriceSourceInput = PriceSourceInput(
    provider = provider,
    symbol = symbol,
    since = since
  )

}
