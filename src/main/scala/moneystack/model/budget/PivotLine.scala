package moneystack.model.budget

/**
  * @param amountsMinor
  *   one amount for each column, in their order
  */
final case class PivotLine(
    key: Option[String],
    name: String,
    totalMinor: Long,
    amountsMinor: List[Long]
)
