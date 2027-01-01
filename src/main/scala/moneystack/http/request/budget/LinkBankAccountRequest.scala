package moneystack.http.request.budget

import java.time.LocalDate

import moneystack.model.budget.BudgetAccountId

/**
  * @param budgetAccountId
  *   None stops loading its transactions, and keeps those that are there
  * @param since
  *   None is 180 days ago
  */
final case class LinkBankAccountRequest(
    budgetAccountId: Option[BudgetAccountId],
    since: Option[LocalDate]
)
