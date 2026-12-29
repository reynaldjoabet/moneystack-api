package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.Title

/**
  * A scheduled payment due in a budget's period, in the budget's currency. Unpaid bills are
  * `covered`, in due order, while what is left of the budget still pays for them; `uncoveredMinor`
  * on the status is how much is missing.
  */
final case class ScheduledBill(
    recurringTransactionId: RecurringTransactionId,
    title: Title,
    due: LocalDate,
    amountMinor: Long,
    paid: Boolean,
    covered: Boolean
)
