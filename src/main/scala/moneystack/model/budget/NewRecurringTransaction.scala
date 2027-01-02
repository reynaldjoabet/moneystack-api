package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.{FreeText, Frequency, Title}

/**
  * @param lastDayOfMonth
  *   due on the last day of the month, for monthly and yearly recurring transactions
  * @param pastTransactionIds
  *   payments it already had, such as those of a suggestion. They become part of it
  */
final case class NewRecurringTransaction(
    kind: RecurringTransactionKind,
    title: Title,
    budgetAccountId: BudgetAccountId,
    txKind: TransactionKind,
    amountMinor: Long,
    categoryId: Option[CategoryId],
    payeeId: Option[PayeeId],
    note: Option[FreeText],
    frequency: Frequency,
    interval: Option[Int],
    startDate: LocalDate,
    endDate: Option[LocalDate],
    maxOccurrences: Option[Int],
    autoPay: Option[Boolean],
    remindDaysBefore: Option[Int],
    lastDayOfMonth: Option[Boolean] = None,
    pastTransactionIds: Option[List[TransactionId]] = None
)
