package moneystack.model.budget

/**
  * For goals `amountMinor` is saved; for loans it is outstanding.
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
