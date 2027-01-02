package moneystack.model.budget

import moneystack.model.money.CurrencyCode
import moneystack.model.Period

/**
  * `expected...` add up the planned payments, and those of loans, in the period.
  *
  * @param closingBalanceMinor
  *   the balance as the period ends
  */
final case class BudgetCalendar(
    period: Period,
    currency: CurrencyCode,
    days: List[CalendarDay],
    lowBalances: List[LowBalance],
    expectedIncomeMinor: Long,
    expectedExpenseMinor: Long,
    closingBalanceMinor: Long
) derives CanEqual
