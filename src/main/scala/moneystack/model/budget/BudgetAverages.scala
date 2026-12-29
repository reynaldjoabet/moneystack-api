package moneystack.model.budget

/**
  * What a budget's earlier periods spent: the last one, and the mean over `periods` of them.
  */
final case class BudgetAverages(
    budgetId: BudgetId,
    amountMinor: Long,
    periods: Int,
    lastSpentMinor: Option[Long],
    averageSpentMinor: Option[Long]
) derives CanEqual
