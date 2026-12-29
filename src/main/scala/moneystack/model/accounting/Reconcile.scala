package moneystack.model.accounting

object Reconcile {

  /**
    * Statement closing balance less opening balance and ticked lines; zero means the statement
    * agrees.
    */
  def difference(
      reconciliation: Reconciliation,
      reconciliationLines: List[ReconciliationLine]
  ): (Long, Long) = {
    val cleared = reconciliationLines.filter(_.cleared).map(_.amountMinor).sum
    (cleared, reconciliation.closingMinor - reconciliation.openingMinor - cleared)
  }

}
