package moneystack.http.response.budget

import java.time.LocalDate

import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import moneystack.model.Title

final case class UpcomingTransaction(
    recurringTransactionId: RecurringTransactionId,
    title: Title,
    kind: RecurringTransactionKind,
    txKind: TransactionKind,
    due: LocalDate,
    amountMinor: Long,
    currency: CurrencyCode,
    overdue: Boolean,
    remind: Boolean
)
