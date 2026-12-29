package moneystack.model.budget

import moneystack.model.{Period, Title}
import moneystack.model.money.CurrencyCode

/**
  * `availableMinor` is the amount plus any rollover; the daily allowance spreads what's left over
  * the remaining days; `projectedMinor` extrapolates the pace so far.
  */
final case class BudgetStatus(
    budgetId: BudgetId,
    name: Title,
    period: Period,
    currency: CurrencyCode,
    amountMinor: Long,
    rolloverMinor: Long,
    availableMinor: Long,
    spentMinor: Long,
    remainingMinor: Long,
    usedPct: BigDecimal,
    daysLeft: Long,
    dailyAllowanceMinor: Long,
    projectedMinor: Long,
    over: Boolean,
    categories: List[LimitStatus],
    note: Option[String] = None,
    rolloverReset: Boolean = false,
    pace: Option[Pace] = None,
    bills: List[ScheduledBill] = Nil,
    uncoveredMinor: Long = 0L
) derives CanEqual
