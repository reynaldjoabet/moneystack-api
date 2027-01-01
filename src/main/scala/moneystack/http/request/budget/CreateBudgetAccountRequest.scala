package moneystack.http.request.budget

import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import moneystack.model.Title

final case class CreateBudgetAccountRequest(
    name: Title,
    kind: BudgetAccountKind,
    currency: CurrencyCode,
    openingBalanceMinor: Option[Long]
)
