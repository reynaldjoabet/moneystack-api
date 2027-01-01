package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.{Frequency, Title}
import moneystack.model.money.CurrencyCode

/**
  * A recurring transaction the user may want to make: it has what
  * `CreateRecurringTransactionRequest` asks for, and starts on `nextDue`. `transactionIds` can be
  * its `pastTransactionIds`.
  */
final case class RecurringTransactionSuggestion(
    budgetAccountId: BudgetAccountId,
    txKind: TransactionKind,
    payeeId: Option[PayeeId],
    title: Title,
    categoryId: Option[CategoryId],
    amountMinor: Long,
    currency: CurrencyCode,
    frequency: Frequency,
    interval: Int,
    lastDate: LocalDate,
    nextDue: LocalDate,
    count: Int,
    transactionIds: List[TransactionId]
)
