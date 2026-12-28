package moneystack.service.budget

import moneystack.model.budget.*
import moneystack.model.money.FxTable

/**
  * What the reading services need next to the sums of the database: the accounts a user can see,
  * the categories and the rates.
  */
final case class BudgetSnapshot(
    budgetAccounts: List[BudgetAccount],
    categories: List[Category],
    fx: FxTable
) {

  val budgetAccountsById: Map[BudgetAccountId, BudgetAccount] =
    budgetAccounts.map(a => a.id -> a).toMap

}
