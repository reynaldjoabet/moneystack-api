package moneystack.model.budget

/**
  * The amounts of a table.
  *
  * @param inside
  *   by line and column. What has two tags is in two of them
  *
  * @param countedOnce
  *   without a key for the tag, so that each entry is in one of them, for the totals over all tags.
  *   The same as `inside` in a table without tags
  */
final case class PivotAmounts(inside: List[PivotAmount], countedOnce: List[PivotAmount])
