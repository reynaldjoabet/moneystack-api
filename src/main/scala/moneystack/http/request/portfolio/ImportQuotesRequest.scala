package moneystack.http.request.portfolio

import moneystack.model.portfolio.Quote

final case class ImportQuotesRequest(quotes: List[Quote])
