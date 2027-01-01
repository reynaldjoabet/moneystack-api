package moneystack.service.budget

import moneystack.model.budget.*
import moneystack.model.money.FxTable
import resourceserver.model.jose.Subject

/**
  * What the reading services need next to the sums of the database: whose snapshot it is, the
  * accounts this user can see, the categories and the rates.
  */
final case class BudgetSnapshot(
    user: Subject,
    budgetAccounts: List[BudgetAccount],
    categories: List[Category],
    fx: FxTable
) {

  val budgetAccountsById: Map[BudgetAccountId, BudgetAccount] =
    budgetAccounts.map(a => a.id -> a).toMap

}
