package moneystack.model.budget

import java.time.LocalDate

final case class TrendPoint(start: LocalDate, incomeMinor: Long, expenseMinor: Long, netMinor: Long)
    derives CanEqual
