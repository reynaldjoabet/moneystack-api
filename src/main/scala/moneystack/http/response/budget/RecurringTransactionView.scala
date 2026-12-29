package moneystack.http.response.budget

import java.time.LocalDate

import moneystack.model.budget.*

final case class RecurringTransactionView(
    recurringTransaction: RecurringTransaction,
    nextDue: Option[LocalDate],
    monthlyCostMinor: Long
)
