package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.money.CurrencyCode

final case class Summary(
    from: LocalDate,
    to: LocalDate,
    currency: CurrencyCode,
    incomeMinor: Long,
    expenseMinor: Long,
    netMinor: Long,
    savingsRatePct: Option[BigDecimal],
    averageDailyExpenseMinor: Long,
    transactions: Int
) derives CanEqual
