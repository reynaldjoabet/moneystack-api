package moneystack.model.budget

import moneystack.model.{Period, Title}
import moneystack.model.money.CurrencyCode

/**
  * @param availableMinor
  *   the amount plus any rollover
  * @param dailyAllowanceMinor
  *   what's left over, spread over the remaining days
  * @param projectedMinor
  *   extrapolates the pace so far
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
