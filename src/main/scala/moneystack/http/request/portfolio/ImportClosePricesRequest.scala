package moneystack.http.request.portfolio

import moneystack.model.portfolio.ClosePrice

final case class ImportClosePricesRequest(prices: List[ClosePrice])
