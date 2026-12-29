package moneystack.model.budget

import moneystack.model.money.CurrencyCode
import moneystack.model.Title

final case class BudgetAccountBalance(
    budgetAccountId: BudgetAccountId,
    name: Title,
    kind: BudgetAccountKind,
    currency: CurrencyCode,
    balanceMinor: Long,
    baseMinor: Long
)
