package moneystack.model.budget

final case class PivotAmount(
    lineKey: Option[String],
    columnKey: Option[String],
    amountMinor: Long
)
