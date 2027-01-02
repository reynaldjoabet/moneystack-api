package moneystack.model.budget

import moneystack.model.Period
import resourceserver.model.jose.Subject

/**
  * Which transactions `user` asks for.
  *
  * @param budgetAccounts
  *   where they are looked for: some of `visible`
  * @param visible
  *   all accounts the user can see. What a transaction says about another account is not searched
  * @param converted
  *   the limits for the accounts whose amounts are compared in another currency, instead of `min`
  *   and `max`
  */
final case class TransactionQuery(
    user: Subject,
    budgetAccounts: List[BudgetAccountId],
    visible: List[BudgetAccountId],
    period: Period,
    category: Option[CategoryId],
    search: Option[TransactionSearch],
    tags: List[TagId],
    excludedTags: List[TagId],
    min: Option[Long],
    max: Option[Long],
    converted: List[(List[BudgetAccountId], AmountLimits)],
    limit: Int
)
