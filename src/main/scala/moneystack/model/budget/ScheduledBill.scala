package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.Title

/**
  * A scheduled payment due in a budget's period, in the budget's currency.
  *
  * @param covered
  *   for an unpaid bill, whether what is left of the budget still pays for it, taking the bills in
  *   due order; `uncoveredMinor` on the status is how much is missing
  */
final case class ScheduledBill(
    recurringTransactionId: RecurringTransactionId,
    title: Title,
    due: LocalDate,
    amountMinor: Long,
    paid: Boolean,
    covered: Boolean
)
