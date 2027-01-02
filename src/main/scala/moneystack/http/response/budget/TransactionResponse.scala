package moneystack.http.response.budget

import java.time.{Instant, LocalDate}

import moneystack.model.{FreeText, Title}
import moneystack.model.budget.{
  BudgetAccountId,
  BudgetId,
  CategoryId,
  CategorySource,
  ObjectiveId,
  PayeeId,
  RecurringTransactionId,
  Split,
  TagId,
  Transaction,
  TransactionId,
  TransactionKind
}
import resourceserver.model.jose.Subject

/**
  * A [[Transaction]] without the keys that recognise a repeated import, and without `createdBy`,
  * which is always the owner. The owner stays, because others can see what is in a shared account.
  */
final case class TransactionResponse(
    id: TransactionId,
    ownerId: Subject,
    budgetAccountId: BudgetAccountId,
    kind: TransactionKind,
    amountMinor: Long,
    date: LocalDate,
    title: Title,
    note: Option[FreeText],
    categoryId: Option[CategoryId],
    categorySource: CategorySource,
    payeeId: Option[PayeeId],
    tags: List[TagId],
    splits: List[Split],
    toBudgetAccountId: Option[BudgetAccountId],
    toAmountMinor: Option[Long],
    refundOf: Option[TransactionId],
    objectiveId: Option[ObjectiveId],
    recurringTransactionId: Option[RecurringTransactionId],
    dueDate: Option[LocalDate],
    excludedBudgets: List[BudgetId],
    createdAt: Instant,
    excludeFromStats: Boolean,
    needsReview: Boolean
)

object TransactionResponse {

  def from(transaction: Transaction): TransactionResponse = TransactionResponse(
    id = transaction.id,
    ownerId = transaction.ownerId,
    budgetAccountId = transaction.budgetAccountId,
    kind = transaction.kind,
    amountMinor = transaction.amountMinor,
    date = transaction.date,
    title = transaction.title,
    note = transaction.note,
    categoryId = transaction.categoryId,
    categorySource = transaction.categorySource,
    payeeId = transaction.payeeId,
    tags = transaction.tags,
    splits = transaction.splits,
    toBudgetAccountId = transaction.toBudgetAccountId,
    toAmountMinor = transaction.toAmountMinor,
    refundOf = transaction.refundOf,
    objectiveId = transaction.objectiveId,
    recurringTransactionId = transaction.recurringTransactionId,
    dueDate = transaction.dueDate,
    excludedBudgets = transaction.excludedBudgets,
    createdAt = transaction.createdAt,
    excludeFromStats = transaction.excludeFromStats,
    needsReview = transaction.needsReview
  )

}
