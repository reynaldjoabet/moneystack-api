package moneystack.http.response.budget

import java.time.Instant

import moneystack.model.budget.{
  BudgetAccountId,
  PayeeId,
  RejectedRecurringTransaction,
  RejectedRecurringTransactionId,
  TransactionKind
}
import moneystack.model.Title

/**
  * A [[RejectedRecurringTransaction]] without its owner, who is always the caller.
  */
final case class RejectedRecurringTransactionResponse(
    id: RejectedRecurringTransactionId,
    budgetAccountId: BudgetAccountId,
    txKind: TransactionKind,
    payeeId: Option[PayeeId],
    title: Title,
    amountMinor: Long,
    createdAt: Instant
)

object RejectedRecurringTransactionResponse {

  def from(
      rejectedRecurringTransaction: RejectedRecurringTransaction
  ): RejectedRecurringTransactionResponse = RejectedRecurringTransactionResponse(
    id = rejectedRecurringTransaction.id,
    budgetAccountId = rejectedRecurringTransaction.budgetAccountId,
    txKind = rejectedRecurringTransaction.txKind,
    payeeId = rejectedRecurringTransaction.payeeId,
    title = rejectedRecurringTransaction.title,
    amountMinor = rejectedRecurringTransaction.amountMinor,
    createdAt = rejectedRecurringTransaction.createdAt
  )

}
