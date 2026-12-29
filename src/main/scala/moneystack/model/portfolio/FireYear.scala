package moneystack.model.portfolio

final case class FireYear(
    age: Int,
    start: BigDecimal,
    contribution: BigDecimal,
    growth: BigDecimal,
    withdrawal: BigDecimal,
    end: BigDecimal
)
