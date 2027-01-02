package moneystack.model.budget

/**
  * Spending under one tag; a transaction with several of the asked tags counts under each.
  *
  * @param overTarget
  *   compares `pctOfIncome` with the tag's target, when there is both
  */
final case class TagTotal(
    tagId: TagId,
    name: String,
    amountMinor: Long,
    pctOfTags: BigDecimal,
    pctOfIncome: Option[BigDecimal],
    targetPct: Option[BigDecimal] = None,
    overTarget: Option[Boolean] = None
) derives CanEqual
