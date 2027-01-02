package moneystack.model.budget

/**
  * What the sums of a report are kept apart by, besides account and kind.
  *
  * @param tags
  *   without it the entries have no tags
  * @param categories
  *   without it the entries have neither a category nor the budgets that don't count them
  */
final case class EntryGroups(
    days: EntryDays,
    tags: Boolean = false,
    transactions: Boolean = false,
    categories: Boolean = true
)
