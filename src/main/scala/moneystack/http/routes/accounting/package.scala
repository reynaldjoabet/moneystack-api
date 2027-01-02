package moneystack.http.routes.accounting

import moneystack.http.error.LedgerApiError
import moneystack.http.routes.RouteHandler
import moneystack.model.error.LedgerError

private[accounting] val accountingHandler: RouteHandler[LedgerError] =
  RouteHandler[LedgerError](LedgerApiError.of)
