package moneystack.http.routes.accounting

import moneystack.http.error.LedgerApiError
import moneystack.http.routes.HandlerSupport
import moneystack.model.error.LedgerError

private[accounting] val accountingHandlerSupport: HandlerSupport[LedgerError] =
  HandlerSupport[LedgerError](LedgerApiError.of)
