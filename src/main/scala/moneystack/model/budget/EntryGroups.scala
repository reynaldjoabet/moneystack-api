package moneystack.model.budget

/**
  * What the sums of a report are kept apart by, besides account, kind, category and the budgets
  * that don't count them. Without `tags` the entries have none.
  */
final case class EntryGroups(
    days: EntryDays,
    tags: Boolean = false,
    transactions: Boolean = false
)
