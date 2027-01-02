package moneystack.http.request.portfolio

import java.time.LocalDate

import moneystack.model.portfolio.*

final case class SetPriceSourceRequest(
    provider: PriceProvider,
    symbol: ProviderSymbol,
    since: Option[LocalDate]
) {

  def priceSourceInput: PriceSourceInput = PriceSourceInput(
    provider = provider,
    symbol = symbol,
    since = since
  )

}
