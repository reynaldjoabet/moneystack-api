package moneystack.model.budget

import java.time.Instant

import moneystack.model.Title
import resourceserver.model.jose.Subject

/**
  * An account that its owner offers to a user, who sees nothing else of it before accepting.
  */
final case class BudgetAccountInvitation(
    budgetAccountId: BudgetAccountId,
    budgetAccountName: Title,
    ownerId: Subject,
    createdAt: Instant
)
