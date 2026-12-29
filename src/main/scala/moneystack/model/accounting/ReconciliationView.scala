package moneystack.model.accounting

final case class ReconciliationView(
    reconciliation: Reconciliation,
    lines: List[ReconciliationLine],
    clearedMinor: Long,
    differenceMinor: Long
)
