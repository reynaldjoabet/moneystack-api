package moneystack.http.request.budget

import java.time.LocalDate

import moneystack.model.{FreeText, Frequency, Title}
import moneystack.model.budget.*

/**
  * @param lastDayOfMonth
  *   due on the last day of the month, for monthly and yearly recurring transactions
  * @param pastTransactionIds
  *   payments it already had, such as those of a suggestion. They become part of it
  */
final case class CreateRecurringTransactionRequest(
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
) {

  def toNewRecurringTransaction: NewRecurringTransaction = NewRecurringTransaction(
    kind = kind,
    title = title,
    budgetAccountId = budgetAccountId,
    txKind = txKind,
    amountMinor = amountMinor,
    categoryId = categoryId,
    payeeId = payeeId,
    note = note,
    frequency = frequency,
    interval = interval,
    startDate = startDate,
    endDate = endDate,
    maxOccurrences = maxOccurrences,
    autoPay = autoPay,
    remindDaysBefore = remindDaysBefore,
    lastDayOfMonth = lastDayOfMonth,
    pastTransactionIds = pastTransactionIds
  )

}
