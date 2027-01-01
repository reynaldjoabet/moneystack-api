package moneystack.http.request.budget

import java.time.LocalDate

import moneystack.model.{FreeText, Frequency, Title}
import moneystack.model.budget.*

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
    /**
      * Due on the last day of the month, for monthly and yearly recurring transactions.
      */
    lastDayOfMonth: Option[Boolean] = None,
    /**
      * Payments it already had, such as those of a suggestion. They become part of it.
      */
    pastTransactionIds: Option[List[TransactionId]] = None
)
