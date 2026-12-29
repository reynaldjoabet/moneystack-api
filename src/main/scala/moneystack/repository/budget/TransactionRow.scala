package moneystack.repository.budget

import java.time.{Instant, LocalDate}

import moneystack.model.{FreeText, Title}
import moneystack.model.budget.*
import moneystack.repository.codecs.budget.given
import moneystack.repository.codecs.given
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.DbCodec

/**
  * The columns of `budget.transactions`: a transaction without its splits.
  */
private[repository] final case class TransactionRow(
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
    toBudgetAccountId: Option[BudgetAccountId],
    toAmountMinor: Option[Long],
    refundOf: Option[TransactionId],
    objectiveId: Option[ObjectiveId],
    recurringTransactionId: Option[RecurringTransactionId],
    dueDate: Option[LocalDate],
    excludedBudgets: List[BudgetId],
    importKey: Option[String],
    createdBy: Subject,
    createdAt: Instant,
    excludeFromStats: Boolean,
    needsReview: Boolean,
    toImportKey: Option[String]
) derives DbCodec {

  def toTransaction(splits: List[Split]): Transaction =
    Transaction(
      id,
      ownerId,
      budgetAccountId,
      kind,
      amountMinor,
      date,
      title,
      note,
      categoryId,
      categorySource,
      payeeId,
      tags,
      splits,
      toBudgetAccountId,
      toAmountMinor,
      refundOf,
      objectiveId,
      recurringTransactionId,
      dueDate,
      excludedBudgets,
      importKey,
      createdBy,
      createdAt,
      excludeFromStats,
      needsReview,
      toImportKey
    )

}

private[repository] object TransactionRow {

  def of(transaction: Transaction): TransactionRow =
    TransactionRow(
      transaction.id,
      transaction.ownerId,
      transaction.budgetAccountId,
      transaction.kind,
      transaction.amountMinor,
      transaction.date,
      transaction.title,
      transaction.note,
      transaction.categoryId,
      transaction.categorySource,
      transaction.payeeId,
      transaction.tags,
      transaction.toBudgetAccountId,
      transaction.toAmountMinor,
      transaction.refundOf,
      transaction.objectiveId,
      transaction.recurringTransactionId,
      transaction.dueDate,
      transaction.excludedBudgets,
      transaction.importKey,
      transaction.createdBy,
      transaction.createdAt,
      transaction.excludeFromStats,
      transaction.needsReview,
      transaction.toImportKey
    )

}
