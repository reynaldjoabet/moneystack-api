package moneystack.model.budget

import java.time.LocalDate

final case class RecurringTransactionView(
    recurringTransaction: RecurringTransaction,
    nextDue: Option[LocalDate],
    monthlyCostMinor: Long
)
