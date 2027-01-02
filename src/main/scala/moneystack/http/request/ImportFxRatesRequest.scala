package moneystack.http.request

import moneystack.model.money.FxQuote

final case class ImportFxRatesRequest(rates: List[FxQuote])
