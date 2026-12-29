package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.Title

/**
  * An unpaid scheduled payment, in its account's currency.
  */
final case class CalendarPayment(
    recurringTransactionId: RecurringTransactionId,
    title: Title,
    budgetAccountId: BudgetAccountId,
    txKind: TransactionKind,
    due: LocalDate,
    amountMinor: Long,
    currency: CurrencyCode
)
