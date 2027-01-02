package moneystack.model.budget

/**
  * @param amountMinor
  *   saved so far for a goal, outstanding for a loan
  */
final case class ObjectiveProgress(
    objective: Objective,
    principalMinor: Long,
    repaidMinor: Long,
    amountMinor: Long,
    remainingMinor: Long,
    pct: BigDecimal,
    linked: Int
) derives CanEqual
