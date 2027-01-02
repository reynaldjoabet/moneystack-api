package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode

final case class Holdings(
    asOf: LocalDate,
    currency: CurrencyCode,
    positions: List[HoldingView],
    cash: BigDecimal,
    investments: BigDecimal,
    total: BigDecimal,
    costBasis: BigDecimal,
    unrealized: BigDecimal
)
