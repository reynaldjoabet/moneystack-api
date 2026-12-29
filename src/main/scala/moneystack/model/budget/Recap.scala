package moneystack.model.budget

import java.time.YearMonth

final case class Recap(
    month: YearMonth,
    summary: Summary,
    topCategories: List[CategoryTotal],
    largestExpense: Option[TransactionId],
    previousExpenseMinor: Long,
    expenseChangePct: Option[BigDecimal]
) derives CanEqual
