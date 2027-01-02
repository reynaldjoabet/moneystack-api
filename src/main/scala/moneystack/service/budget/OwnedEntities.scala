package moneystack.service.budget

import moneystack.model.budget.*

/**
  * What the owner has.
  *
  * @param purchases
  *   need only hold the transactions a new refund names
  * @param budgets
  *   only needed for a request that leaves some out
  */
final case class OwnedEntities(
    budgetAccounts: List[BudgetAccount],
    categories: List[Category],
    payees: List[Payee],
    tags: List[Tag],
    objectives: List[Objective],
    rules: List[Rule],
    purchases: List[Transaction] = Nil,
    budgets: Set[BudgetId] = Set.empty
) {

  lazy val payeeOf: String => Option[Payee] = Payees.finder(payees)
  lazy val usableRules: List[Rule]          = Rules.usable(rules, categories)

}
