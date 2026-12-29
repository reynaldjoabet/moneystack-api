package moneystack.model.budget

import java.time.Instant

import resourceserver.model.jose.Subject

/**
  * Read-only access to an account for another user (household sharing).
  */
final case class BudgetAccountShare(
    budgetAccountId: BudgetAccountId,
    userId: Subject,
    createdAt: Instant
)
