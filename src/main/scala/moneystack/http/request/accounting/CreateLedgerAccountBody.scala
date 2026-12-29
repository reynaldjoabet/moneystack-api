package moneystack.http.request.accounting

import moneystack.model.accounting.*
import moneystack.model.money.CurrencyCode
import moneystack.model.Title

final case class CreateLedgerAccountBody(
    code: AccountCode,
    name: Title,
    accountType: AccountType,
    currency: Option[CurrencyCode],
    parentId: Option[LedgerAccountId]
)
