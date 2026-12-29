package moneystack.model.budget

import java.time.LocalDate

/**
  * What a user set on one period of a budget, keyed by the period's first day.
  */
final case class BudgetPeriodMark(
    budgetId: BudgetId,
    periodStart: LocalDate,
    note: Option[String],
    rolloverReset: Boolean
)
