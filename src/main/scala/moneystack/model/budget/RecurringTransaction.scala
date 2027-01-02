package moneystack.model.budget

import java.time.{Instant, LocalDate}

import moneystack.model.{FreeText, Frequency, Title}
import resourceserver.model.jose.Subject

/**
  * A recurring transaction. Occurrence n is due `n x interval` units after `startDate` (monthly
  * dates keep the start's day, clamped to short months). It ends after `maxOccurrences` or
  * `endDate`.
  *
  * @param autoPay
  *   records the next occurrence automatically once due
  * @param nextIndex
  *   the next unpaid occurrence
  * @param lastDayOfMonth
  *   it is due on the last day of its month
  * @param movedTo
  *   another day for the next occurrence only; the ones after it stay where they are
  */
final case class RecurringTransaction(
    id: RecurringTransactionId,
    ownerId: Subject,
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
    lastDayOfMonth: Boolean = false,
    movedTo: Option[LocalDate] = None
) {

  /**
    * As it is once the next occurrence is paid or skipped.
    */
  def advanced: RecurringTransaction = copy(nextIndex = nextIndex + 1, movedTo = None)
}
