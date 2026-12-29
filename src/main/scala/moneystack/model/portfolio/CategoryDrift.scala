package moneystack.model.portfolio

final case class CategoryDrift(
    category: String,
    value: BigDecimal,
    actualPct: BigDecimal,
    targetPct: BigDecimal,
    driftPct: BigDecimal
)
