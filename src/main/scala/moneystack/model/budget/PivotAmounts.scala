package moneystack.model.budget

/**
  * The amounts of a table: those inside, and the totals at its sides. They are added up separately,
  * because what has two tags is in two lines but only once in the total.
  */
final case class PivotAmounts(
    inside: List[PivotAmount],
    ofLines: List[PivotAmount],
    ofColumns: List[PivotAmount],
    ofAll: List[PivotAmount]
)
