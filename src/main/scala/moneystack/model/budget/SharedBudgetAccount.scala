package moneystack.model.budget

import moneystack.model.Title
import resourceserver.model.jose.Subject

/**
  * An account of a user, and who else can see it.
  */
final case class SharedBudgetAccount(
    budgetAccountId: BudgetAccountId,
    budgetAccountName: Title,
    members: List[Subject]
)
