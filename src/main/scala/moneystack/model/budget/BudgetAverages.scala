package moneystack.model.budget

/**
  * What a budget's earlier periods spent: the last one, and the mean over several of them.
  *
  * @param periods
  *   how many periods the mean is over
  */
final case class BudgetAverages(
    budgetId: BudgetId,
    amountMinor: Long,
    periods: Int,
    lastSpentMinor: Option[Long],
    averageSpentMinor: Option[Long]
) derives CanEqual
