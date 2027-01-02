package moneystack.http.routes.accounting

import moneystack.http.error.LedgerApiError
import moneystack.http.routes.UserRequestHandler
import moneystack.model.error.LedgerError

private[accounting] val accountingUserRequestHandler: UserRequestHandler[LedgerError] =
  UserRequestHandler[LedgerError](LedgerApiError.of)
