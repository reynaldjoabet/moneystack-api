package moneystack.http.response.budget

import java.time.{Instant, LocalDate}

import moneystack.model.{FreeText, Frequency, Title}
import moneystack.model.budget.{
  BudgetAccountId,
  CategoryId,
  PayeeId,
  RecurringTransaction,
  RecurringTransactionId,
  RecurringTransactionKind,
  TransactionKind
}

/**
  * A [[RecurringTransaction]] without its owner, who is always the caller.
  */
final case class RecurringTransactionResponse(
    id: RecurringTransactionId,
    kind: RecurringTransactionKind,
    title: Title,
    budgetAccountId: BudgetAccountId,
    txKind: TransactionKind,
    amountMinor: Long,
    categoryId: Option[CategoryId],
    payeeId: Option[PayeeId],
    note: Option[FreeText],
    frequency: Frequency,
    interval: Int,
    startDate: LocalDate,
    endDate: Option[LocalDate],
    maxOccurrences: Option[Int],
    autoPay: Boolean,
    remindDaysBefore: Int,
    nextIndex: Int,
    active: Boolean,
    createdAt: Instant,
    lastDayOfMonth: Boolean,
    movedTo: Option[LocalDate]
)

object RecurringTransactionResponse {

  def from(recurringTransaction: RecurringTransaction): RecurringTransactionResponse =
    RecurringTransactionResponse(
      id = recurringTransaction.id,
      kind = recurringTransaction.kind,
      title = recurringTransaction.title,
      budgetAccountId = recurringTransaction.budgetAccountId,
      txKind = recurringTransaction.txKind,
      amountMinor = recurringTransaction.amountMinor,
      categoryId = recurringTransaction.categoryId,
      payeeId = recurringTransaction.payeeId,
      note = recurringTransaction.note,
      frequency = recurringTransaction.frequency,
      interval = recurringTransaction.interval,
      startDate = recurringTransaction.startDate,
      endDate = recurringTransaction.endDate,
      maxOccurrences = recurringTransaction.maxOccurrences,
      autoPay = recurringTransaction.autoPay,
      remindDaysBefore = recurringTransaction.remindDaysBefore,
      nextIndex = recurringTransaction.nextIndex,
      active = recurringTransaction.active,
      createdAt = recurringTransaction.createdAt,
      lastDayOfMonth = recurringTransaction.lastDayOfMonth,
      movedTo = recurringTransaction.movedTo
    )

}
