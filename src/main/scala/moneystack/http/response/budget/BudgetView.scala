package moneystack.http.response.budget

import moneystack.model.budget.*

final case class BudgetView(budget: Budget, status: Option[BudgetStatus])
