package moneystack.model.budget

/**
  * `amountsMinor` has one amount for each column, in their order.
  */
final case class PivotLine(
    key: Option[String],
    name: String,
    totalMinor: Long,
    amountsMinor: List[Long]
)
