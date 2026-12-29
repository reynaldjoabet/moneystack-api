package moneystack.http.response.budget

import moneystack.model.budget.*

final case class BudgetAccountView(budgetAccount: BudgetAccount, shared: Boolean)
