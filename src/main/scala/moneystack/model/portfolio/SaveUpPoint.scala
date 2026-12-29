package moneystack.model.portfolio

import java.time.YearMonth

final case class SaveUpPoint(
    month: YearMonth,
    nominal: BigDecimal,
    optimistic: BigDecimal,
    pessimistic: BigDecimal,
    target: BigDecimal
)
