package moneystack.model.budget

import java.time.Instant

import moneystack.model.Title
import resourceserver.model.jose.Subject

/**
  * What the owner said is no recurring transaction, so that it isn't suggested again: with this
  * payee or title, and for about this amount.
  */
final case class RejectedRecurringTransaction(
    id: RejectedRecurringTransactionId,
    ownerId: Subject,
    budgetAccountId: BudgetAccountId,
    txKind: TransactionKind,
    payeeId: Option[PayeeId],
    title: Title,
    amountMinor: Long,
    createdAt: Instant
)
